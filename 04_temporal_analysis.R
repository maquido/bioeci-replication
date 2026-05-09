# ============================================================================
# 04_temporal_analysis.R
#
# Análisis temporal del BioECI 2017-2024 con dos clasificaciones:
#   - V1 (baseline): bioeconomía amplia
#   - V5 (manufactured): solo bioeconomía transformadora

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
N_CORES     <- max(1L, min(total_cores - 1L, 6L))
cat(sprintf("[Paralelización] Núcleos detectados: %d | A usar: %d\n",
            total_cores, N_CORES))

# ============================================================================
# DEFINICIÓN DE V1 Y V5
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

v5_chapters <- setdiff(v1_chapters, sprintf("%02d", 1:14))
v5_specific <- v1_specific

versions <- list(
  V1 = list(chapters = v1_chapters, specific = v1_specific,
            label = "V1: bioeconomía amplia"),
  V5 = list(chapters = v5_chapters, specific = v5_specific,
            label = "V5: bioeconomía transformadora")
)

# ============================================================================
# FUNCIONES (auto-contenidas para exportar al cluster)
# ============================================================================

is_biobased_v <- function(hs6_codes, chapters_set, specific_set) {
  hs6_codes <- formatC(as.character(hs6_codes), width = 6, flag = "0")
  (substr(hs6_codes, 1, 2) %in% chapters_set) | (hs6_codes %in% specific_set)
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

compute_eci_pci <- function(M) {
  diversity <- rowSums(M); ubiquity <- colSums(M)
  Mc  <- M / diversity;   Mp <- t(t(M) / ubiquity)
  Mcc <- Mc %*% t(Mp)
  e   <- eigen(Mcc); ord <- order(-abs(e$values))
  eci_raw <- Re(e$vectors[, ord][, 2])
  if (cor(eci_raw, diversity) < 0) eci_raw <- -eci_raw
  eci <- (eci_raw - mean(eci_raw)) / sd(eci_raw)

  Mpp <- t(Mp) %*% Mc
  ep  <- eigen(Mpp); ordp <- order(-abs(ep$values))
  pci_raw <- Re(ep$vectors[, ordp][, 2])
  if (cor(pci_raw, -ubiquity) < 0) pci_raw <- -pci_raw
  pci <- (pci_raw - mean(pci_raw)) / sd(pci_raw)

  list(eci = setNames(eci, rownames(M)), pci = setNames(pci, colnames(M)),
       diversity = diversity, ubiquity = ubiquity)
}

# Función principal que corre UN año × UNA versión (va a cada worker)
compute_year_version <- function(task) {
  library(data.table)
  library(dplyr)
  
  trade <- data.table::fread(task$trade_file, 
                             colClasses = c(k = "character"),
                             showProgress = FALSE)
  trade[, k := formatC(k, width = 6, flag = "0")]
  cp_all <- trade[, .(value = sum(v)), by = .(country = i, product = k)]
  rm(trade); gc(verbose = FALSE)
  
  cp_all[, is_bio := is_biobased_v(product, task$v_spec$chapters, task$v_spec$specific)]
  cp_bio <- cp_all[is_bio == TRUE, .(country, product, value)]
  
  Y   <- build_matrix(cp_bio)
  R   <- compute_rca(Y)
  M   <- binarize(R)
  res <- compute_eci_pci(M)
  
  df_country <- data.frame(
    year      = task$year,
    version   = task$vname,
    country   = names(res$eci),
    bioeci    = unname(res$eci),
    diversity = unname(res$diversity),
    stringsAsFactors = FALSE
  )
  df_country$rank <- rank(-df_country$bioeci, ties.method = "min")
  
  df_product <- data.frame(
    year     = task$year,
    version  = task$vname,
    product  = names(res$pci),
    pci      = unname(res$pci),
    ubiquity = unname(res$ubiquity),
    stringsAsFactors = FALSE
  )
  
  list(country = df_country, product = df_product)
}

# ============================================================================
# CARGA DE CATÁLOGOS 
# ============================================================================

cat(strrep("=", 70), "\n")
cat("ANÁLISIS TEMPORAL DEL BIOECI 2017-2024 [PARALELO]\n")
cat("Versiones: V1 (amplia) y V5 (manufacturados)\n")
cat(strrep("=", 70), "\n\n")

t_start <- Sys.time()

trade_files   <- list.files(BACI_DIR, pattern = "^BACI_HS.*_Y.*\\.csv$", full.names = TRUE)
country_files <- list.files(BACI_DIR, pattern = "^country_codes.*\\.csv$",  full.names = TRUE)
product_files <- list.files(BACI_DIR, pattern = "^product_codes.*\\.csv$",  full.names = TRUE)

if (!length(trade_files)) stop("No se encontraron archivos BACI en ", BACI_DIR)
cat("Archivos de comercio encontrados:", length(trade_files), "\n\n")

countries <- fread(country_files[1])
products  <- fread(product_files[1], colClasses = c(code = "character"))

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

prod_cols <- tolower(colnames(products))
pcode_idx <- grep("code", prod_cols)[1]
pdesc_idx <- grep("desc|name", prod_cols)[1]
prod_lookup <- data.frame(
  product     = formatC(as.character(products[[pcode_idx]]), width = 6, flag = "0"),
  description = as.character(products[[pdesc_idx]]),
  stringsAsFactors = FALSE
)

# ============================================================================
# LOOP TEMPORAL: lectura secuencial, estimación paralela por versión
# ============================================================================

panel_country <- list()
panel_product <- list()
counter <- 0L

for (trade_file in trade_files) {
  year <- as.integer(sub(".*_Y(\\d{4})_.*", "\\1", basename(trade_file)))
  cat(sprintf("\n[Año %d] Leyendo %s...\n", year, basename(trade_file)))
  
  t0 <- Sys.time()
  trade <- fread(trade_file, colClasses = c(k = "character"))
  trade[, k := formatC(k, width = 6, flag = "0")]
  cp_all <- trade[, .(value = sum(v)), by = .(country = i, product = k)]
  rm(trade); gc(verbose = FALSE)
  cat(sprintf("  Leído en %.1fs\n", as.numeric(Sys.time() - t0, units = "secs")))
  
  # Preparar matrices bio para V1 y V5 ANTES del cluster
  cp_bio_list <- lapply(names(versions), function(vname) {
    v <- versions[[vname]]
    cp_all[is_biobased_v(product, v$chapters, v$specific) == TRUE,
           .(country, product, value)]
  })
  names(cp_bio_list) <- names(versions)
  
  # Paralelizar solo la estimación (eigen) entre V1 y V5
  cl <- parallel::makeCluster(min(N_CORES, length(versions)))
  parallel::clusterExport(cl,
                          c("build_matrix", "compute_rca", "binarize", "compute_eci_pci",
                            "cp_bio_list", "versions"),
                          envir = environment()
  )
  parallel::clusterEvalQ(cl, library(data.table))
  
  res_list <- parallel::parLapply(cl, names(versions), function(vname) {
    cp_bio <- cp_bio_list[[vname]]
    Y   <- build_matrix(cp_bio)
    R   <- compute_rca(Y)
    M   <- binarize(R)
    compute_eci_pci(M)
  })
  parallel::stopCluster(cl)
  names(res_list) <- names(versions)
  
  # Acumular resultados
  for (vname in names(versions)) {
    res <- res_list[[vname]]
    
    df_c <- data.frame(
      year = year, version = vname,
      country = names(res$eci), bioeci = unname(res$eci),
      diversity = unname(res$diversity), stringsAsFactors = FALSE
    )
    df_c$rank <- rank(-df_c$bioeci, ties.method = "min")
    counter <- counter + 1L
    panel_country[[counter]] <- df_c
    
    df_p <- data.frame(
      year = year, version = vname,
      product = names(res$pci), pci = unname(res$pci),
      ubiquity = unname(res$ubiquity), stringsAsFactors = FALSE
    )
    panel_product[[counter]] <- df_p
    
    cat(sprintf("  %s: %d países, %d productos OK\n",
                vname, length(res$eci), length(res$pci)))
  }
}

# Consolidar listas en data.frames
panel_country <- do.call(rbind, panel_country)
panel_product <- do.call(rbind, panel_product)




# Agregar nombres
panel_country <- panel_country |>
  left_join(country_lookup, by = "country") |>
  arrange(version, year, rank)

panel_product <- panel_product |>
  left_join(prod_lookup, by = "product") |>
  arrange(version, year, -pci)

# Guardar paneles
write.csv(panel_country, file.path(OUTPUT_DIR, "temporal_panel_country_year.csv"), row.names = FALSE)
write.csv(panel_product, file.path(OUTPUT_DIR, "temporal_panel_product_year.csv"), row.names = FALSE)
cat(sprintf("\nPanel país-año: %d filas guardadas\n", nrow(panel_country)))
cat(sprintf("Panel producto-año: %d filas guardadas\n", nrow(panel_product)))

# ============================================================================
# ANÁLISIS 1: LATAM
# ============================================================================

cat("\n", strrep("=", 70), "\n", sep = "")
cat("ANÁLISIS 1: LATAM Y COLOMBIA\n")
cat(strrep("=", 70), "\n")

latam_iso <- c("COL","MEX","BRA","ARG","CHL","PER","ECU","URY",
               "PRY","BOL","VEN","CRI","PAN","GTM","DOM")

latam_panel <- if ("iso3" %in% colnames(panel_country)) {
  panel_country |> filter(iso3 %in% latam_iso)
} else {
  panel_country |> filter(grepl(
    "Colombia|Mexico|Brazil|Argentina|Chile|Peru|Ecuador|Uruguay|Paraguay|Bolivia|Venezuela|Costa Rica|Panama|Guatemala|Dominican",
    country_name))
}

years_avail <- sort(unique(panel_country$year))
y_first <- min(years_avail); y_last <- max(years_avail)

ranks_v1 <- latam_panel |>
  filter(version == "V1") |>
  select(country_name, year, rank) |>
  pivot_wider(names_from = year, values_from = rank, names_prefix = "rank_") |>
  arrange(.data[[paste0("rank_", y_last)]])

cat("\nRanking LATAM — V1:\n"); print(ranks_v1, row.names = FALSE)

write.csv(latam_panel, file.path(OUTPUT_DIR, "temporal_latam_panel.csv"), row.names = FALSE)

# ============================================================================
# ANÁLISIS 2: CAMBIOS DE RANKING
# ============================================================================

cat("\n", strrep("=", 70), "\n", sep = "")
cat("ANÁLISIS 2: PAÍSES QUE MÁS SUBIERON Y BAJARON\n")
cat(strrep("=", 70), "\n")

for (vname in c("V1", "V5")) {
  changes <- panel_country |>
    filter(version == vname, year %in% c(y_first, y_last)) |>
    select(country_name, any_of("iso3"), year, rank, bioeci) |>
    pivot_wider(names_from = year, values_from = c(rank, bioeci)) |>
    mutate(
      rank_change  = .data[[paste0("rank_",  y_first)]] - .data[[paste0("rank_",  y_last)]],
      bioeci_change = .data[[paste0("bioeci_", y_last)]] - .data[[paste0("bioeci_", y_first)]]
    ) |>
    filter(!is.na(rank_change))

  cat(sprintf("\n--- %s: TOP 15 SUBIDORES %d→%d ---\n", vname, y_first, y_last))
  print(head(changes |> arrange(desc(rank_change)), 15), row.names = FALSE)
  cat(sprintf("\n--- %s: TOP 15 BAJADORES %d→%d ---\n", vname, y_first, y_last))
  print(head(changes |> arrange(rank_change), 15), row.names = FALSE)

  write.csv(changes,
            file.path(OUTPUT_DIR, sprintf("temporal_changes_%s.csv", vname)),
            row.names = FALSE)
}

# ============================================================================
# ANÁLISIS 3: PERSISTENCIA
# ============================================================================

cat("\n", strrep("=", 70), "\n", sep = "")
cat("ANÁLISIS 3: PERSISTENCIA DEL RANKING\n")
cat(strrep("=", 70), "\n")

persistence_summary <- data.frame()
for (vname in c("V1", "V5")) {
  wide <- panel_country |>
    filter(version == vname) |>
    select(country, year, bioeci) |>
    pivot_wider(names_from = year, values_from = bioeci, names_prefix = "y")

  wide_complete <- wide[complete.cases(wide), ]
  if (nrow(wide_complete) > 10) {
    cor_p <- cor(wide_complete[[paste0("y", y_first)]], wide_complete[[paste0("y", y_last)]], method = "pearson")
    cor_s <- cor(wide_complete[[paste0("y", y_first)]], wide_complete[[paste0("y", y_last)]], method = "spearman")

    rank_wide <- panel_country |>
      filter(version == vname) |>
      select(country, year, rank) |>
      pivot_wider(names_from = year, values_from = rank, names_prefix = "y")
    rank_cols <- grep("^y\\d{4}$", colnames(rank_wide), value = TRUE)
    avg_vol <- mean(apply(rank_wide[, rank_cols], 1, sd, na.rm = TRUE), na.rm = TRUE)

    cat(sprintf("\n%s: Pearson %.3f | Spearman %.3f | Volatilidad media: %.1f puestos\n",
                vname, cor_p, cor_s, avg_vol))

    persistence_summary <- rbind(persistence_summary, data.frame(
      version = vname, cor_pearson = round(cor_p, 3),
      cor_spearman = round(cor_s, 3), avg_rank_vol = round(avg_vol, 1),
      n_countries = nrow(wide_complete), stringsAsFactors = FALSE
    ))
  }
}
write.csv(persistence_summary,
          file.path(OUTPUT_DIR, "temporal_persistence_summary.csv"), row.names = FALSE)

# ============================================================================
# ANÁLISIS 4: CAMBIOS EN PCI DE PRODUCTOS
# ============================================================================

cat("\n", strrep("=", 70), "\n", sep = "")
cat("ANÁLISIS 4: PRODUCTOS QUE MÁS CAMBIARON EN COMPLEJIDAD (V1)\n")
cat(strrep("=", 70), "\n")

prod_changes <- panel_product |>
  filter(version == "V1", year %in% c(y_first, y_last)) |>
  select(product, description, year, pci) |>
  pivot_wider(names_from = year, values_from = pci, names_prefix = "pci_") |>
  filter(!is.na(.data[[paste0("pci_", y_first)]]),
         !is.na(.data[[paste0("pci_", y_last)]])) |>
  mutate(pci_change = .data[[paste0("pci_", y_last)]] - .data[[paste0("pci_", y_first)]])

cat(sprintf("\nTOP 15 PRODUCTOS — MAYOR GANANCIA DE PCI %d→%d:\n", y_first, y_last))
print(head(prod_changes |> arrange(desc(pci_change)), 15), row.names = FALSE)
cat(sprintf("\nTOP 15 PRODUCTOS — MAYOR PÉRDIDA DE PCI %d→%d:\n", y_first, y_last))
print(head(prod_changes |> arrange(pci_change), 15), row.names = FALSE)

write.csv(prod_changes,
          file.path(OUTPUT_DIR, "temporal_product_changes_V1.csv"), row.names = FALSE)

# ============================================================================
# ANÁLISIS 5: COLOMBIA EN DETALLE
# ============================================================================

cat("\n", strrep("=", 70), "\n", sep = "")
cat("ANÁLISIS 5: TRAYECTORIA DE COLOMBIA\n")
cat(strrep("=", 70), "\n")

col_panel <- panel_country |>
  filter(grepl("Colombia", country_name) |
           (("iso3" %in% colnames(panel_country)) & iso3 == "COL")) |>
  arrange(version, year)

if (nrow(col_panel) > 0) {
  print(col_panel[, c("year", "version", "bioeci", "rank", "diversity")], row.names = FALSE)
  for (vname in c("V1", "V5")) {
    col_v <- col_panel |> filter(version == vname) |> arrange(year)
    if (nrow(col_v) >= 2) {
      cat(sprintf("\n%s: Ranking %d→%d (%+d) | BioECI %.3f→%.3f (%+.3f)\n",
                  vname, col_v$rank[1], col_v$rank[nrow(col_v)],
                  col_v$rank[1] - col_v$rank[nrow(col_v)],
                  col_v$bioeci[1], col_v$bioeci[nrow(col_v)],
                  col_v$bioeci[nrow(col_v)] - col_v$bioeci[1]))
    }
  }
  writeLines(
    capture.output(print(col_panel[, c("year","version","bioeci","rank","diversity")],
                         row.names = FALSE)),
    file.path(OUTPUT_DIR, "temporal_colombia_trajectory.txt")
  )
}

# ============================================================================
# CIERRE
# ============================================================================

elapsed_total <- as.numeric(Sys.time() - t_start, units = "mins")
cat("\n", strrep("=", 70), "\n", sep = "")
cat("ANÁLISIS TEMPORAL COMPLETO\n")
cat(sprintf("  Tiempo total (incluyendo I/O y análisis): %.1f min\n", elapsed_total))
cat(sprintf("  Núcleos utilizados: %d de %d disponibles\n", N_CORES, total_cores))
cat(strrep("=", 70), "\n", sep = "")
cat("\nArchivos generados en", OUTPUT_DIR, ":\n")
for (f in list.files(OUTPUT_DIR, pattern = "^temporal_")) cat("  -", f, "\n")
cat("\nResumen de persistencia:\n")
print(persistence_summary, row.names = FALSE)
