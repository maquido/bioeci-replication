# ============================================================================
# 02_compute_bioeci.R
#
# Cálculo del Bioeconomic Complexity Index (BioECI) a partir de datos BACI.
#
# Replica la metodología de Hidalgo et al. (2007, 2009) e Hidalgo & Stojkoski (2025):
#   1. Filtra productos bio-based del flujo de comercio bilateral
#   2. Construye matriz país-producto de exportaciones (Ycp)
#   3. Calcula RCA (Balassa, 1965): Rcp = (Ycp/Yc) / (Yp/Y)
#   4. Binariza: Mcp = 1 si Rcp >= 1, 0 si no
#   5. Aplica método de reflexiones (segundo eigenvector de Mcc')
#   6. Normaliza ECI a media 0, sd 1
#
# PARALELIZACIÓN:
#   Detecta automáticamente los núcleos del procesador y paraleliza el cálculo
#   de ECI estándar y BioECI de forma simultánea.
#
# 
# 
# 
# ============================================================================

# ============================================================================
# CONFIGURACIÓN
# ============================================================================

BACI_DIR   <- "data/baci"
OUTPUT_DIR <- "output"
CLASSIFICATION_FILE <- "01_biobased_classification.R"

# ============================================================================
# PAQUETES
# ============================================================================

pkgs <- c("data.table", "dplyr", "tidyr", "parallel")
invisible(lapply(pkgs, function(p) {
  if (!requireNamespace(p, quietly = TRUE)) install.packages(p)
  library(p, character.only = TRUE)
}))

source(CLASSIFICATION_FILE)
dir.create(OUTPUT_DIR, recursive = TRUE, showWarnings = FALSE)

# ============================================================================
# DETECCIÓN DE NÚCLEOS Y CONFIGURACIÓN DE CLUSTER
# ============================================================================

setup_parallel <- function() {
  total_cores <- parallel::detectCores(logical = TRUE)
  # Dejar un núcleo libre para el sistema operativo
  use_cores <- max(1L, total_cores - 1L)
  cat(sprintf(
    "\n[Paralelización] Núcleos detectados: %d | Núcleos a usar: %d\n",
    total_cores, use_cores
  ))
  use_cores
}

N_CORES <- setup_parallel()

# ============================================================================
# FUNCIONES NUMÉRICAS
# ============================================================================

load_baci_data <- function(baci_dir) {
  cat("\n[1/5] Cargando datos BACI desde:", baci_dir, "\n")
  trade_files   <- list.files(baci_dir, pattern = "^BACI_HS.*_Y.*\\.csv$", full.names = TRUE)
  country_files <- list.files(baci_dir, pattern = "^country_codes.*\\.csv$",  full.names = TRUE)
  product_files <- list.files(baci_dir, pattern = "^product_codes.*\\.csv$",  full.names = TRUE)

  if (!length(trade_files))   stop("No se encontraron archivos BACI_HS*_Y*.csv en ", baci_dir)
  if (!length(country_files)) stop("No se encontró country_codes*.csv en ", baci_dir)
  if (!length(product_files)) stop("No se encontró product_codes*.csv en ", baci_dir)

  # Usar el archivo del año más reciente
  years      <- as.integer(sub(".*_Y(\\d{4})_.*", "\\1", basename(trade_files)))
  trade_file <- trade_files[which.max(years)]
  cat("  Archivo:", basename(trade_file), "\n")
  cat("  Leyendo (puede tardar 1-3 min)...\n")

  trade    <- fread(trade_file, colClasses = c(k = "character"))
  countries <- fread(country_files[1])
  products  <- fread(product_files[1], colClasses = c(code = "character"))

  cat("  Filas:", format(nrow(trade), big.mark = ","), "\n")
  cat("  Años:", paste(sort(unique(trade$t)), collapse = ", "), "\n")

  list(trade = trade, countries = countries, products = products)
}

aggregate_exports <- function(trade) {
  cat("\n[2/5] Agregando exportaciones por país-producto...\n")
  trade[, k := formatC(k, width = 6, flag = "0")]
  cp <- trade[, .(value = sum(v)), by = .(country = i, product = k)]
  cat("  Pares país-producto:", format(nrow(cp), big.mark = ","), "\n")
  cp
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
  diversity <- rowSums(M)
  ubiquity  <- colSums(M)
  Mc  <- M / diversity
  Mp  <- t(t(M) / ubiquity)
  Mcc <- Mc %*% t(Mp)
  e   <- eigen(Mcc)
  ord <- order(-abs(e$values))
  eci_raw <- Re(e$vectors[, ord][, 2])
  if (cor(eci_raw, diversity) < 0) eci_raw <- -eci_raw
  eci <- (eci_raw - mean(eci_raw)) / sd(eci_raw)

  Mpp <- t(Mp) %*% Mc
  ep  <- eigen(Mpp)
  ordp <- order(-abs(ep$values))
  pci_raw <- Re(ep$vectors[, ordp][, 2])
  if (cor(pci_raw, -ubiquity) < 0) pci_raw <- -pci_raw
  pci <- (pci_raw - mean(pci_raw)) / sd(pci_raw)

  list(
    eci      = setNames(eci, rownames(M)),
    pci      = setNames(pci, colnames(M)),
    diversity = diversity,
    ubiquity  = ubiquity
  )
}

extract_country_lookup <- function(countries) {
  cols     <- tolower(colnames(countries))
  code_idx <- which(cols %in% c("country_code", "code", "i", "country_id"))[1]
  if (is.na(code_idx)) code_idx <- grep("code", cols)[1]
  name_idx <- which(cols == "country_name")[1]
  if (is.na(name_idx)) name_idx <- grep("name", cols)[1]
  iso3_idx <- grep("iso_3digit|iso3|iso_3", cols)[1]

  lk <- data.frame(
    country      = as.character(countries[[code_idx]]),
    country_name = as.character(countries[[name_idx]]),
    stringsAsFactors = FALSE
  )
  if (!is.na(iso3_idx)) lk$iso3 <- as.character(countries[[iso3_idx]])
  lk
}

# ============================================================================
# PIPELINE PRINCIPAL
# ============================================================================

run_bioeci <- function(baci_dir = BACI_DIR, output_dir = OUTPUT_DIR,
                       n_cores = N_CORES) {
  cat(strrep("=", 70), "\n")
  cat("CÁLCULO DEL BIOECONOMIC COMPLEXITY INDEX (BioECI)\n")
  cat("Metodología: Hidalgo et al. (2007, 2009); Hidalgo & Stojkoski (2025)\n")
  cat(strrep("=", 70), "\n")

  t_start <- Sys.time()

  # 1. Cargar datos
  dat <- load_baci_data(baci_dir)
  trade <- dat$trade; countries <- dat$countries; products <- dat$products

  # 2. Agregar
  cp_all <- aggregate_exports(trade)
  rm(trade); gc(verbose = FALSE)

  # 3. Filtrar bio
  cat("\n[3/5] Filtrando productos bio-based (V1 baseline)...\n")
  cp_all[, is_bio := is_biobased(product)]
  cp_bio <- cp_all[is_bio == TRUE, .(country, product, value)]
  cat("  Productos bio activos:", length(unique(cp_bio$product)), "\n")

  # 4. ESTIMACIÓN PARALELA: ECI estándar + BioECI simultáneamente
  cat(sprintf("\n[4/5] Estimando ECI estándar y BioECI en paralelo (%d núcleos)...\n",
              n_cores))

  # Preparar las dos matrices ANTES de lanzar el cluster
  # (evitar serializar data.table entre workers — más eficiente)
  Y_std <- build_matrix(cp_all[, .(country, product, value)])
  Y_bio <- build_matrix(cp_bio)

  tasks <- list(
    std = list(Y = Y_std, label = "ECI estándar"),
    bio = list(Y = Y_bio, label = "BioECI")
  )

  is_windows <- .Platform$OS.type == "windows"

  if (is_windows) {
    cl <- parallel::makeCluster(min(n_cores, 2L))  
    on.exit(parallel::stopCluster(cl), add = TRUE)
    # Exportar funciones al cluster
    parallel::clusterExport(cl, c("compute_rca", "binarize", "compute_eci_pci"),
                            envir = environment())
    results <- parallel::parLapply(cl, tasks, function(task) {
      cat(task$label, "...\n")
      R   <- compute_rca(task$Y)
      M   <- binarize(R)
      res <- compute_eci_pci(M)
      cat("  ", task$label, "listo:", nrow(M), "paises x", ncol(M), "productos\n")
      res
    })
  } else {
    results <- parallel::mclapply(tasks, function(task) {
      R   <- compute_rca(task$Y)
      M   <- binarize(R)
      compute_eci_pci(M)
    }, mc.cores = min(n_cores, 2L))
  }

  res_std <- results[["std"]]
  res_bio <- results[["bio"]]
  cat("  Estimación paralela completada.\n")

  # 5. Combinar y exportar
  cat("\n[5/5] Generando outputs...\n")
  country_lookup <- extract_country_lookup(countries)

  df_std <- data.frame(
    country          = names(res_std$eci),
    ECI_standard     = unname(res_std$eci),
    diversity_standard = unname(res_std$diversity),
    stringsAsFactors = FALSE
  )
  df_bio <- data.frame(
    country      = names(res_bio$eci),
    BioECI       = unname(res_bio$eci),
    diversity_bio = unname(res_bio$diversity),
    stringsAsFactors = FALSE
  )

  df_out <- df_bio |>
    left_join(df_std, by = "country") |>
    left_join(country_lookup, by = "country") |>
    mutate(
      BioECI_rank       = rank(-BioECI,       ties.method = "min"),
      ECI_standard_rank = rank(-ECI_standard, ties.method = "min", na.last = "keep"),
      rank_change       = ECI_standard_rank - BioECI_rank
    ) |>
    arrange(desc(BioECI))

  cols_out <- c("BioECI_rank", "country_name")
  if ("iso3" %in% colnames(df_out)) cols_out <- c(cols_out, "iso3")
  cols_out <- c(cols_out, "BioECI", "ECI_standard", "ECI_standard_rank",
                "rank_change", "diversity_bio", "diversity_standard")
  df_out <- df_out[, cols_out]

  # Guardar ranking
  write.csv(df_out, file.path(output_dir, "bioeci_country_ranking.csv"), row.names = FALSE)
  cat("  Ranking guardado: bioeci_country_ranking.csv\n")

  # Guardar PCI
  pci_df <- data.frame(
    product     = names(res_bio$pci),
    PCI_bio     = unname(res_bio$pci),
    ubiquity_bio = unname(res_bio$ubiquity),
    stringsAsFactors = FALSE
  )
  prod_cols <- tolower(colnames(products))
  pcode_idx <- grep("code", prod_cols)[1]
  pdesc_idx <- grep("desc|name", prod_cols)[1]
  if (!is.na(pcode_idx) && !is.na(pdesc_idx)) {
    prod_lookup <- data.frame(
      product     = formatC(as.character(products[[pcode_idx]]), width = 6, flag = "0"),
      description = as.character(products[[pdesc_idx]]),
      stringsAsFactors = FALSE
    )
    pci_df <- merge(pci_df, prod_lookup, by = "product", all.x = TRUE)
  }
  pci_df <- pci_df[order(-pci_df$PCI_bio), ]
  write.csv(pci_df, file.path(output_dir, "bioeci_product_complexity.csv"), row.names = FALSE)

  # Imprimir resultados
  cat("\n", strrep("=", 70), "\n", sep = "")
  cat("TOP 20 — PAÍSES CON MAYOR BIOECI\n")
  cat(strrep("=", 70), "\n", sep = "")
  print(head(df_out, 20), row.names = FALSE)

  cat("\n", strrep("=", 70), "\n", sep = "")
  cat("LATAM\n")
  cat(strrep("=", 70), "\n", sep = "")
  latam_iso <- c("COL","MEX","BRA","ARG","CHL","PER","ECU","URY",
                 "PRY","BOL","VEN","CRI","PAN","GTM","DOM")
  if ("iso3" %in% colnames(df_out)) {
    latam_df <- df_out[df_out$iso3 %in% latam_iso, ]
  } else {
    latam_df <- df_out[grepl("Colombia|Mexico|Brazil|Argentina|Chile|Peru|Ecuador|Uruguay|Paraguay|Bolivia|Venezuela|Costa Rica|Panama|Guatemala|Dominican",
                             df_out$country_name), ]
  }
  print(latam_df[order(latam_df$BioECI_rank), ], row.names = FALSE)

  elapsed <- as.numeric(Sys.time() - t_start, units = "mins")
  cat(sprintf("\nTiempo total: %.1f minutos\n", elapsed))
  cat(sprintf("Núcleos utilizados: %d de %d disponibles\n",
              min(n_cores, 2L), parallel::detectCores()))

  invisible(list(country_results = df_out, product_results = pci_df))
}

# ============================================================================
# EJECUTAR
# ============================================================================
results <- run_bioeci()
