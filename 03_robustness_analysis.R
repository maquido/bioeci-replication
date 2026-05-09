# ============================================================================
# 03_robustness_analysis.R  
#
# Análisis de robustez del BioECI: prueba 5 variantes de clasificación bio-based
# y compara los rankings resultantes.
#
#
# OUTPUTS:
#   - output/robustness_correlation_matrix.csv
#   - output/robustness_top20_overlap.csv
#   - output/robustness_latam_stability.csv
#   - output/robustness_country_rankings_all_versions.csv
#   - output/robustness_summary.txt
# ============================================================================

# ============================================================================
# CONFIGURACIÓN
# ============================================================================

BACI_DIR   <- "data/baci"
OUTPUT_DIR <- "output"

# ============================================================================
# PAQUETES
# ============================================================================

pkgs <- c("data.table", "dplyr", "tidyr", "parallel")
invisible(lapply(pkgs, function(p) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}))

dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# ============================================================================
# DETECCIÓN DE NÚCLEOS
# ============================================================================

total_cores <- parallel::detectCores(logical = TRUE)
N_CORES     <- max(1L, total_cores - 1L)
cat(sprintf("[Paralelización] Núcleos detectados: %d | A usar: %d\n",
            total_cores, N_CORES))

# ============================================================================
# DEFINICIÓN DE LAS 5 VARIANTES
# ============================================================================

v1_chapters <- sprintf("%02d", c(1:24, 41:49, 50:53))
v1_specific <- c(
  "290543","290544","291814","291815","292242","292249",
  "293621","293622","293623","293624","293625","293626","293627","293628","293629",
  "294110","294120","294130","294140","294150","294190",
  "300210","300220","300230","300290",
  "330111","330112","330113","330119","330124","330125","330129","330130","330190",
  "350110","350190","350211","350219","350220","350290","350300","350400",
  "350510","350520","350610","350710","350790",
  "380510","380590","380610","380620","380630","380690","380700",
  "960110","960190","960200","960310"
)

v2_chapters <- sprintf("%02d", 1:24)
v2_specific <- character(0)

v3_chapters <- setdiff(v1_chapters, c("24", "43"))
v3_specific <- v1_specific

v4_chapters  <- c(v1_chapters, "30")
v4_bioplastics <- c("390690","391390","391400","560311","560312")
v4_specific  <- c(v1_specific, v4_bioplastics)

v5_chapters <- setdiff(v1_chapters, sprintf("%02d", 1:14))
v5_specific <- v1_specific

classification_versions <- list(
  V1_baseline    = list(chapters = v1_chapters, specific = v1_specific,
                        description = "Baseline: Caps 1-24, 41-49, 50-53 + 58 específicos"),
  V2_strict_agro = list(chapters = v2_chapters, specific = v2_specific,
                        description = "Estricta: solo agro/alimentos (Caps 1-24)"),
  V3_no_tobacco  = list(chapters = v3_chapters, specific = v3_specific,
                        description = "Sin tabaco ni peletería (V1 - Cap 24 - Cap 43)"),
  V4_broad       = list(chapters = v4_chapters, specific = v4_specific,
                        description = "Amplia: V1 + farma completo + bioplásticos"),
  V5_manufactured = list(chapters = v5_chapters, specific = v5_specific,
                         description = "Solo manufacturados: V1 sin Caps 1-14")
)

# ============================================================================
# FUNCIONES (deben ser auto-contenidas para exportarse al cluster)
# ============================================================================

is_biobased_v <- function(hs6_codes, chapters_set, specific_set) {
  hs6_codes <- formatC(as.character(hs6_codes), width = 6, flag = "0")
  chapters  <- substr(hs6_codes, 1, 2)
  (chapters %in% chapters_set) | (hs6_codes %in% specific_set)
}

build_matrix <- function(cp_df, min_c = 1e3, min_p = 1e3) {
  cp_dt <- as.data.table(cp_df)
  M     <- dcast(cp_dt, country ~ product, value.var = "value", fill = 0)
  ctry  <- M$country
  M     <- as.matrix(M[, -1])
  rownames(M) <- as.character(ctry)
  M[rowSums(M) >= min_c, colSums(M) >= min_p, drop = FALSE]
}

compute_rca <- function(Y) {
  Yc <- rowSums(Y); Yp <- colSums(Y); Yt <- sum(Y)
  (Y / Yc) / matrix(Yp / Yt, nrow(Y), ncol(Y), byrow = TRUE)
}

binarize <- function(R, thr = 1.0) {
  M <- (R >= thr) * 1L
  M[rowSums(M) > 0, colSums(M) > 0, drop = FALSE]
}

compute_eci <- function(M) {
  diversity <- rowSums(M); ubiquity <- colSums(M)
  Mc  <- M / diversity
  Mp  <- t(t(M) / ubiquity)
  Mcc <- Mc %*% t(Mp)
  e   <- eigen(Mcc)
  ord <- order(-abs(e$values))
  eci_raw <- Re(e$vectors[, ord][, 2])
  if (cor(eci_raw, diversity) < 0) eci_raw <- -eci_raw
  eci <- (eci_raw - mean(eci_raw)) / sd(eci_raw)
  setNames(eci, rownames(M))
}

# Función que corre UNA versión completa (se envía a cada worker)
compute_one_version <- function(vname, v_spec, cp_all_dt) {
  # Filtrar bio para esta versión
  cp_all_dt[, is_bio := is_biobased_v(product, v_spec$chapters, v_spec$specific)]
  cp_bio <- cp_all_dt[is_bio == TRUE, .(country, product, value)]

  n_products   <- length(unique(cp_bio$product))
  total_value  <- sum(cp_bio$value)

  Y   <- build_matrix(cp_bio)
  R   <- compute_rca(Y)
  M   <- binarize(R)
  eci <- compute_eci(M)

  df <- data.frame(
    country = names(eci),
    eci     = unname(eci),
    stringsAsFactors = FALSE
  )
  df$rank <- rank(-df$eci, ties.method = "min")

  list(
    results  = df,
    summary  = data.frame(
      version                    = vname,
      description                = v_spec$description,
      n_chapters                 = length(v_spec$chapters),
      n_specific_codes           = length(v_spec$specific),
      n_bio_products_with_trade  = n_products,
      bio_export_value_USD_bn    = round(total_value / 1e6, 2),
      n_countries_in_eci         = length(eci),
      stringsAsFactors = FALSE
    )
  )
}

# ============================================================================
# CARGA DE DATOS (una sola vez, compartida entre workers)
# ============================================================================

cat(strrep("=", 70), "\n")
cat("ANÁLISIS DE ROBUSTEZ DEL BIOECI - 5 VARIANTES [PARALELO]\n")
cat(strrep("=", 70), "\n\n")

cat("[1/4] Cargando datos BACI...\n")
trade_files   <- list.files(BACI_DIR, pattern = "^BACI_HS.*_Y.*\\.csv$", full.names = TRUE)
country_files <- list.files(BACI_DIR, pattern = "^country_codes.*\\.csv$",  full.names = TRUE)

if (!length(trade_files)) stop("No se encontraron archivos BACI en ", BACI_DIR)

years      <- as.integer(sub(".*_Y(\\d{4})_.*", "\\1", basename(trade_files)))
trade_file <- trade_files[which.max(years)]
cat("  Archivo:", basename(trade_file), "\n")
cat("  Cargando...\n")

trade <- fread(trade_file, colClasses = c(k = "character"))
trade[, k := formatC(k, width = 6, flag = "0")]
countries <- fread(country_files[1])

# Country lookup
cols     <- tolower(colnames(countries))
code_idx <- which(cols %in% c("country_code", "code"))[1]
if (is.na(code_idx)) code_idx <- grep("code", cols)[1]
name_idx <- which(cols == "country_name")[1]
if (is.na(name_idx)) name_idx <- grep("name", cols)[1]
iso3_idx <- grep("iso_3digit|iso3|iso_3", cols)[1]

country_lookup <- data.frame(
  country      = as.character(countries[[code_idx]]),
  country_name = as.character(countries[[name_idx]]),
  stringsAsFactors = FALSE
)
if (!is.na(iso3_idx)) country_lookup$iso3 <- as.character(countries[[iso3_idx]])

# Agregación país-producto (común a todas las versiones)
cp_all <- trade[, .(value = sum(v)), by = .(country = i, product = k)]
cat(sprintf("  %s pares país-producto totales\n", format(nrow(cp_all), big.mark = ",")))
rm(trade); gc(verbose = FALSE)

# ============================================================================
# ESTIMACIÓN PARALELA DE LAS 5 VERSIONES
# ============================================================================

cat(sprintf("\n[2/4] Calculando BioECI para 5 variantes en paralelo (%d núcleos)...\n",
            N_CORES))

t_start <- Sys.time()
is_windows <- .Platform$OS.type == "windows"

if (is_windows) {
  cl <- parallel::makeCluster(N_CORES)
  on.exit(parallel::stopCluster(cl), add = TRUE)

  # Exportar todo lo necesario a los workers
  parallel::clusterExport(cl,
                          c("is_biobased_v", "build_matrix", "compute_rca", "binarize", "compute_eci",
                            "compute_one_version", "cp_all", "classification_versions"),
                          envir = environment()
  )
  parallel::clusterEvalQ(cl, {
    library(data.table)
    library(dplyr)
  })

  results_raw <- parallel::parLapply(cl, names(classification_versions), function(vname) {
    compute_one_version(vname, classification_versions[[vname]], cp_all)
  })
} else {
  # Unix/Mac: mclapply (más eficiente, sin necesidad de exportar)
  results_raw <- parallel::mclapply(
    names(classification_versions),
    function(vname) {
      compute_one_version(vname, classification_versions[[vname]], cp_all)
    },
    mc.cores = N_CORES
  )
}

# Reorganizar resultados en listas nombradas
names(results_raw) <- names(classification_versions)
results_list    <- lapply(results_raw, `[[`, "results")
versions_summary <- do.call(rbind, lapply(results_raw, `[[`, "summary"))

elapsed_est <- as.numeric(Sys.time() - t_start, units = "secs")
cat(sprintf("  Estimación completada en %.0f segundos\n", elapsed_est))
cat("\nResumen de versiones:\n")
print(versions_summary, row.names = FALSE)

# ============================================================================
# COMPARACIONES ENTRE VERSIONES 
# ============================================================================

cat("\n[3/4] Comparando versiones entre sí...\n")

all_countries <- Reduce(union, lapply(results_list, `[[`, "country"))
combined      <- data.frame(country = all_countries, stringsAsFactors = FALSE)

versions <- names(results_list)
for (vname in versions) {
  df_v <- results_list[[vname]]
  combined[[paste0(vname, "_eci")]]  <- df_v$eci[match(combined$country, df_v$country)]
  combined[[paste0(vname, "_rank")]] <- df_v$rank[match(combined$country, df_v$country)]
}
combined <- combined |> left_join(country_lookup, by = "country")

write.csv(combined,
          file.path(OUTPUT_DIR, "robustness_country_rankings_all_versions.csv"),
          row.names = FALSE)

# Matriz de correlaciones
n_v         <- length(versions)
pearson_mat <- matrix(NA, n_v, n_v, dimnames = list(versions, versions))
spearman_mat <- matrix(NA, n_v, n_v, dimnames = list(versions, versions))

for (i in seq_len(n_v)) {
  for (j in seq_len(n_v)) {
    xi <- combined[[paste0(versions[i], "_eci")]]
    xj <- combined[[paste0(versions[j], "_eci")]]
    ok <- !is.na(xi) & !is.na(xj)
    if (sum(ok) > 5) {
      pearson_mat[i, j]  <- cor(xi[ok], xj[ok], method = "pearson")
      spearman_mat[i, j] <- cor(xi[ok], xj[ok], method = "spearman")
    }
  }
}

cat("\nMatriz de correlaciones PEARSON:\n");  print(round(pearson_mat,  3))
cat("\nMatriz de correlaciones SPEARMAN:\n"); print(round(spearman_mat, 3))

correlations_long <- data.frame(
  version_1    = rep(versions, each = n_v),
  version_2    = rep(versions, n_v),
  pearson_eci  = as.vector(pearson_mat),
  spearman_rank = as.vector(spearman_mat)
)
write.csv(correlations_long,
          file.path(OUTPUT_DIR, "robustness_correlation_matrix.csv"),
          row.names = FALSE)

# Top-20 overlap
top20_lists <- lapply(results_list, function(df) df[order(-df$eci), "country"][1:20])
overlap_mat <- matrix(NA, n_v, n_v, dimnames = list(versions, versions))
for (i in seq_len(n_v)) for (j in seq_len(n_v)) {
  overlap_mat[i, j] <- length(intersect(top20_lists[[i]], top20_lists[[j]]))
}
cat("\nOverlap Top-20:\n"); print(overlap_mat)

overlap_long <- data.frame(
  version_1        = rep(versions, each = n_v),
  version_2        = rep(versions, n_v),
  top20_overlap    = as.vector(overlap_mat),
  top20_overlap_pct = round(100 * as.vector(overlap_mat) / 20, 1)
)
write.csv(overlap_long, file.path(OUTPUT_DIR, "robustness_top20_overlap.csv"), row.names = FALSE)

# Estabilidad LATAM
latam_iso <- c("COL","MEX","BRA","ARG","CHL","PER","ECU","URY",
               "PRY","BOL","VEN","CRI","PAN","GTM","DOM")

latam_df <- if ("iso3" %in% colnames(combined)) {
  combined[combined$iso3 %in% latam_iso, ]
} else {
  combined[grepl("Colombia|Mexico|Brazil|Argentina|Chile|Peru|Ecuador|Uruguay|Paraguay|Bolivia|Venezuela|Costa Rica|Panama|Guatemala|Dominican",
                 combined$country_name), ]
}

latam_ranks      <- latam_df |>
  select(country_name, any_of("iso3"), ends_with("_rank")) |>
  arrange(.data[["V1_baseline_rank"]])
rank_cols        <- grep("_rank$", colnames(latam_ranks), value = TRUE)
latam_ranks$rank_min   <- apply(latam_ranks[, rank_cols], 1, min, na.rm = TRUE)
latam_ranks$rank_max   <- apply(latam_ranks[, rank_cols], 1, max, na.rm = TRUE)
latam_ranks$rank_range <- latam_ranks$rank_max - latam_ranks$rank_min
latam_ranks$rank_sd    <- round(apply(latam_ranks[, rank_cols], 1, sd, na.rm = TRUE), 1)

print(latam_ranks, row.names = FALSE)
write.csv(latam_ranks, file.path(OUTPUT_DIR, "robustness_latam_stability.csv"), row.names = FALSE)

# ============================================================================
# RESUMEN INTERPRETATIVO
# ============================================================================

cat("\n[4/4] Generando resumen...\n")

mean_sp   <- mean(spearman_mat[upper.tri(spearman_mat)], na.rm = TRUE)
mean_pe   <- mean(pearson_mat[upper.tri(pearson_mat)],   na.rm = TRUE)
mean_ov   <- mean(overlap_mat[upper.tri(overlap_mat)])
mean_per_v <- sapply(versions, function(v)
  mean(spearman_mat[v, setdiff(versions, v)], na.rm = TRUE))
most_diff  <- names(which.min(mean_per_v))
sim_v1     <- spearman_mat["V1_baseline", ]
sim_v1     <- sim_v1[names(sim_v1) != "V1_baseline"]

verdict <- if (mean_sp > 0.85 && mean_ov >= 14) {
  "ROBUSTO. Resultados estables a través de las 5 definiciones."
} else if (mean_sp > 0.70) {
  "PARCIALMENTE ROBUSTO. Consistencia razonable con variaciones notables."
} else {
  "NO ROBUSTO. La definición bio-based afecta materialmente los resultados."
}

col_row <- latam_ranks[grepl("Colombia", latam_ranks$country_name) |
                         (("iso3" %in% colnames(latam_ranks)) & latam_ranks$iso3 == "COL"), ]
col_txt <- if (nrow(col_row) > 0) {
  sprintf("  Colombia: ranking entre %d y %d (rango = %d, sd = %.1f)",
          col_row$rank_min, col_row$rank_max, col_row$rank_range, col_row$rank_sd)
} else "  Colombia: no encontrada"

summ <- sprintf(
"====================================================================
RESUMEN DE ROBUSTEZ DEL BIOECI [PARALELO]
====================================================================

VERSIONES:
  V1: %s
  V2: %s
  V3: %s
  V4: %s
  V5: %s

MÉTRICAS:
  Correlación Pearson promedio:  %.3f
  Correlación Spearman promedio: %.3f
  Overlap promedio Top-20:       %.1f de 20 (%.0f%%)

INTERPRETACIÓN: %s

VERSIÓN MÁS DIVERGENTE: %s (rho prom. con otras: %.3f)

SIMILITUDES CON BASELINE (V1):
  V1 vs V2: rho = %.3f
  V1 vs V3: rho = %.3f
  V1 vs V4: rho = %.3f
  V1 vs V5: rho = %.3f

COLOMBIA:
%s

TIEMPO DE ESTIMACIÓN PARALELA: %.0f segundos (%d núcleos)
",
  classification_versions$V1_baseline$description,
  classification_versions$V2_strict_agro$description,
  classification_versions$V3_no_tobacco$description,
  classification_versions$V4_broad$description,
  classification_versions$V5_manufactured$description,
  mean_pe, mean_sp, mean_ov, mean_ov / 20 * 100,
  verdict,
  most_diff, mean_per_v[[most_diff]],
  sim_v1["V2_strict_agro"], sim_v1["V3_no_tobacco"],
  sim_v1["V4_broad"],       sim_v1["V5_manufactured"],
  col_txt,
  elapsed_est, N_CORES
)

cat(summ)
writeLines(summ, file.path(OUTPUT_DIR, "robustness_summary.txt"))

cat("\n", strrep("=", 70), "\n", sep = "")
cat("ANÁLISIS DE ROBUSTEZ COMPLETO\n")
cat(sprintf("Núcleos usados: %d de %d | Tiempo estimación: %.0fs\n",
            N_CORES, total_cores, elapsed_est))
cat(strrep("=", 70), "\n", sep = "")
for (f in list.files(OUTPUT_DIR, pattern = "^robustness")) cat("  -", f, "\n")
