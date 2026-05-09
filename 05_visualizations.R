# ============================================================================
# 05_visualizations.R  
#
# Generates 14 figures:
#   GROUP A - Global:
#     Fig 1: World map of BioECI (latest year)
#     Fig 2: Scatter — Standard ECI vs BioECI
#     Fig 3: World map of rank change 2017→latest
#   GROUP B - Latin America:
#     Fig 4: Latin America trajectories (line plot)
#     Fig 5: Latin America bump chart
#   GROUP C - Products & Colombia:
#     Fig 6: Top products gaining/losing complexity
#     Fig 7: Bio-diversity Colombia vs peers
#     Fig 8: Composition of Colombia's bio-export basket
#   GROUP D - Bio-product space (networks):
#     Fig 9:  Bio-product space, V1 (broad bioeconomy)
#     Fig 10: Bio-product space, V1 — Colombia highlighted
#     Fig 11: Bio-product space, V5 (manufactured bioeconomy)
#     Fig 12: Bio-product space, V5 — Colombia highlighted
#   GROUP E - LATAM regional maps:
#     Fig 13: LATAM choropleth — BioECI in latest year
#     Fig 14: LATAM map with arrows of rank change 2017→latest
#
# REQUIREMENTS:
#   You must have run 02_compute_bioeci.R and 04_temporal_analysis.R first.
#
# ============================================================================

# ============================================================================
# CONFIGURACION
# ============================================================================

BACI_DIR <- "data/baci"
OUTPUT_DIR <- "output"
FIG_DIR <- "output/figures"

dir.create(FIG_DIR, recursive = TRUE, showWarnings = FALSE)

# ============================================================================
# PAQUETES
# ============================================================================

required_packages <- c("ggplot2", "dplyr", "tidyr", "data.table",
                       "scales", "ggrepel", "treemapify",
                       "rnaturalearth", "rnaturalearthdata", "sf",
                       "igraph", "ggraph", "tidygraph")

missing_pkgs <- required_packages[!required_packages %in% installed.packages()[, "Package"]]
if (length(missing_pkgs) > 0) {
  cat("Installing missing packages:", paste(missing_pkgs, collapse = ", "), "\n")
  install.packages(missing_pkgs, repos = "https://cloud.r-project.org/")
}

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(data.table)
  library(scales)
  library(ggrepel)
  library(treemapify)
  library(rnaturalearth)
  library(rnaturalearthdata)
  library(sf)
  library(igraph)
  library(ggraph)
  library(tidygraph)
})

has_ggbump <- requireNamespace("ggbump", quietly = TRUE)
if (has_ggbump) {
  suppressPackageStartupMessages(library(ggbump))
  cat("  Note: ggbump available — using bump chart for Fig 5\n")
} else {
  cat("  Note: ggbump not installed — Fig 5 will use smooth line fallback\n")
}

# ============================================================================
# JOURNAL THEME 
# ============================================================================

journal_colors <- list(
  bg = "white",
  panel = "white",
  grid = "grey88",
  text = "grey15",
  text_dim = "grey40",
  primary = "#1f4e79",
  secondary = "#c0504d",
  accent = "#e8a33d",
  highlight = "#2e7d32",
  diverge_low = "#762a83",
  diverge_high = "#1b7837",
  neutral = "grey75"
)

theme_journal <- function(base_size = 11) {
  theme_bw(base_size = base_size, base_family = "serif") +
    theme(
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = "grey30", linewidth = 0.4),
      panel.grid.major = element_line(color = journal_colors$grid, linewidth = 0.3),
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold", size = base_size * 1.25,
                                 hjust = 0, color = journal_colors$text,
                                 margin = margin(b = 6)),
      plot.subtitle = element_text(size = base_size * 0.95, hjust = 0,
                                    color = journal_colors$text_dim,
                                    margin = margin(b = 10)),
      plot.caption = element_text(size = base_size * 0.75, hjust = 0,
                                   color = journal_colors$text_dim,
                                   margin = margin(t = 8)),
      axis.title = element_text(size = base_size * 0.95, color = journal_colors$text),
      axis.text = element_text(size = base_size * 0.85, color = journal_colors$text_dim),
      legend.background = element_rect(fill = "white", color = NA),
      legend.key = element_rect(fill = "white", color = NA),
      legend.text = element_text(size = base_size * 0.85, color = journal_colors$text),
      legend.title = element_text(size = base_size * 0.9, color = journal_colors$text,
                                    face = "bold"),
      strip.background = element_rect(fill = "grey95", color = "grey30", linewidth = 0.4),
      strip.text = element_text(face = "bold", color = journal_colors$text),
      plot.margin = margin(15, 15, 15, 15)
    )
}

theme_journal_map <- function(base_size = 11) {
  theme_journal(base_size) +
    theme(
      panel.grid.major = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      axis.text = element_blank(),
      axis.title = element_blank(),
      axis.ticks = element_blank()
    )
}

theme_journal_network <- function(base_size = 11) {
  theme_journal(base_size) +
    theme(
      panel.grid.major = element_blank(),
      panel.border = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      axis.text = element_blank(),
      axis.title = element_blank(),
      axis.ticks = element_blank()
    )
}

save_fig <- function(plot, filename, width = 9, height = 6, dpi = 300) {
  ggsave(file.path(FIG_DIR, paste0(filename, ".png")), plot,
         width = width, height = height, dpi = dpi, bg = "white")
  ggsave(file.path(FIG_DIR, paste0(filename, ".pdf")), plot,
         width = width, height = height, bg = "white")
  cat("  ✓", filename, "\n")
}

# ============================================================================
# CARGAR DATOS
# ============================================================================

cat(strrep("=", 70), "\n")
cat("BIOECI VISUALIZATIONS — JOURNAL STYLE (English)\n")
cat(strrep("=", 70), "\n\n")

cat("[1/4] Loading precomputed data...\n")

panel_country <- fread(file.path(OUTPUT_DIR, "temporal_panel_country_year.csv"))
panel_product <- fread(file.path(OUTPUT_DIR, "temporal_panel_product_year.csv"),
                       colClasses = c(product = "character"))
latam_panel <- fread(file.path(OUTPUT_DIR, "temporal_latam_panel.csv"))
bioeci_ranking <- fread(file.path(OUTPUT_DIR, "bioeci_country_ranking.csv"))
product_complexity <- fread(file.path(OUTPUT_DIR, "bioeci_product_complexity.csv"),
                             colClasses = c(product = "character"))

trade_files <- list.files(BACI_DIR, pattern = "^BACI_HS.*_Y.*\\.csv$", full.names = TRUE)
years_avail <- as.integer(sub(".*_Y(\\d{4})_.*", "\\1", basename(trade_files)))
last_year_file <- trade_files[which.max(years_avail)]
last_year <- max(years_avail)

country_files <- list.files(BACI_DIR, pattern = "^country_codes.*\\.csv$", full.names = TRUE)
product_files <- list.files(BACI_DIR, pattern = "^product_codes.*\\.csv$", full.names = TRUE)
countries_meta <- fread(country_files[1])
products_meta <- fread(product_files[1], colClasses = c(code = "character"))

panel_v1 <- panel_country[version == "V1"]
panel_v5 <- panel_country[version == "V5"]
latam_v1 <- latam_panel[version == "V1"]

cat("  Loaded country panel:", nrow(panel_country), "rows\n")
cat("  Latest year available:", last_year, "\n")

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

is_biobased_v <- function(hs6, chap_set, spec_set) {
  hs6 <- formatC(as.character(hs6), width = 6, flag = "0")
  (substr(hs6, 1, 2) %in% chap_set) | (hs6 %in% spec_set)
}

country_lookup <- {
  cols_lower <- tolower(colnames(countries_meta))
  cat("\n  Columns in country_codes file:", paste(colnames(countries_meta), collapse = ", "), "\n")
  
  # Numeric country code (i / j in BACI trade data)
  code_idx <- which(cols_lower %in% c("country_code", "code", "i", "country_id"))
  if (length(code_idx) == 0) code_idx <- grep("code", cols_lower)
  if (length(code_idx) == 0) stop("Could not find country code column")
  code_idx <- code_idx[1]
  
  # Country name (English, full)
  name_idx <- which(cols_lower == "country_name")
  if (length(name_idx) == 0) name_idx <- grep("^country_name", cols_lower)
  if (length(name_idx) == 0) name_idx <- grep("name", cols_lower)
  name_idx <- name_idx[1]
  
  # ISO 3-letter code
  iso3_idx <- grep("iso_3digit|iso3|iso_3", cols_lower)
  if (length(iso3_idx) == 0) iso3_idx <- grep("iso", cols_lower)
  
  cat("  Using columns:", colnames(countries_meta)[code_idx], "/",
      colnames(countries_meta)[name_idx])
  if (length(iso3_idx) > 0) {
    iso3_idx <- iso3_idx[1]
    cat(" /", colnames(countries_meta)[iso3_idx])
  }
  cat("\n")
  
  df_lookup <- data.frame(
    country = as.character(countries_meta[[code_idx]]),
    country_name = as.character(countries_meta[[name_idx]]),
    stringsAsFactors = FALSE
  )
  if (length(iso3_idx) > 0) {
    df_lookup$iso3 <- as.character(countries_meta[[iso3_idx]])
  } else {
    df_lookup$iso3 <- NA_character_
    cat("  WARNING: no ISO3 column found — maps will not work properly\n")
  }
  df_lookup
}

cat("\n  Loading BACI", last_year, "(may take 1-2 min)...\n")
trade_last <- fread(last_year_file, colClasses = c(k = "character"))
trade_last[, k := formatC(k, width = 6, flag = "0")]
cp_last <- trade_last[, .(value = sum(v)), by = .(country = i, product = k)]

col_code <- as.integer(country_lookup$country[country_lookup$iso3 == "COL"][1])
cat("  Colombia BACI code:", col_code, "\n")

prod_desc <- data.frame(
  product = formatC(as.character(products_meta[[grep("code", tolower(colnames(products_meta)))[1]]]),
                     width = 6, flag = "0"),
  description = as.character(products_meta[[grep("desc|name", tolower(colnames(products_meta)))[1]]]),
  stringsAsFactors = FALSE
)

# Translate Spanish-style country names to English where they appear
country_name_translate <- function(x) {
  x <- gsub("Bolivia \\(Plurinational State of\\)", "Bolivia", x)
  x <- gsub("Venezuela \\(Bolivarian Republic of\\)", "Venezuela", x)
  x <- gsub("Dominican Rep\\.", "Dominican Republic", x)
  x
}

# ============================================================================
# FIG 1 — World map of BioECI (latest year)
# ============================================================================

cat("\n[2/4] Generating figures...\n\n")
cat("Fig 1: World map of BioECI", last_year, "\n")

bioeci_last <- panel_v1[year == last_year, .(iso3, BioECI = bioeci, rank)]
bioeci_last <- bioeci_last[!is.na(iso3) & iso3 != ""]

world <- ne_countries(scale = "medium", returnclass = "sf")
world_data <- world %>% left_join(bioeci_last, by = c("iso_a3" = "iso3"))

fig1 <- ggplot(world_data) +
  geom_sf(aes(fill = BioECI), color = "grey60", linewidth = 0.15) +
  scale_fill_gradient2(
    low = journal_colors$diverge_low,
    mid = "grey92",
    high = journal_colors$diverge_high,
    midpoint = 0,
    na.value = "grey85",
    name = "BioECI",
    breaks = c(-2, -1, 0, 1, 2)
  ) +
  labs(
    title = paste0("Bioeconomic Complexity Index (BioECI), ", last_year),
    subtitle = "Definition V1: agriculture, food, wood, paper, natural fibres, and bio-based chemicals",
    caption = "Source: Authors' calculations using BACI (CEPII). Methodology following Hidalgo & Hausmann (2009)."
  ) +
  theme_journal_map() +
  theme(legend.position = "bottom",
        legend.key.width = unit(2.2, "cm"),
        legend.key.height = unit(0.35, "cm"))

save_fig(fig1, "fig01_world_map_bioeci", width = 11, height = 6.5)

# ============================================================================
# FIG 2 — Standard ECI vs BioECI scatter
# ============================================================================

cat("Fig 2: Standard ECI vs BioECI scatter\n")

scatter_df <- bioeci_ranking %>%
  filter(!is.na(BioECI), !is.na(ECI_standard)) %>%
  mutate(
    diff = BioECI - ECI_standard,
    is_latam = iso3 %in% c("COL", "MEX", "BRA", "ARG", "CHL", "PER", "ECU",
                            "URY", "PRY", "BOL", "VEN", "CRI", "PAN", "GTM", "DOM"),
    is_top_bio = rank(-BioECI) <= 5,
    is_outlier = abs(diff) > 1.2,
    label_country = ifelse(is_latam | is_top_bio | is_outlier, country_name, ""),
    group = case_when(
      iso3 == "COL" ~ "Colombia",
      is_latam ~ "Latin America",
      TRUE ~ "Other countries"
    )
  )

fig2 <- ggplot(scatter_df, aes(x = ECI_standard, y = BioECI)) +
  geom_abline(slope = 1, intercept = 0, color = "grey60", linetype = "dashed") +
  geom_point(aes(color = group, size = group), alpha = 0.85) +
  geom_text_repel(
    aes(label = label_country, color = group),
    size = 3, family = "serif",
    max.overlaps = 25, segment.color = "grey60", segment.alpha = 0.5,
    seed = 42, force = 1.5, box.padding = 0.4, min.segment.length = 0.2
  ) +
  scale_color_manual(values = c("Colombia" = journal_colors$secondary,
                                 "Latin America" = journal_colors$accent,
                                 "Other countries" = journal_colors$primary)) +
  scale_size_manual(values = c("Colombia" = 3.5, "Latin America" = 2.4,
                                "Other countries" = 1.4),
                    guide = "none") +
  labs(
    x = "Standard ECI (overall economic complexity)",
    y = "BioECI (bioeconomic complexity)",
    title = paste("Standard ECI vs. BioECI,", last_year),
    subtitle = "Countries above the dashed line are relatively more sophisticated in bioeconomy than in their overall economic complexity",
    caption = "Diagonal: equivalence between indices. Labels: Latin American countries, Top-5 BioECI, and outliers (|diff| > 1.2).",
    color = NULL
  ) +
  theme_journal() +
  theme(legend.position = "top")

save_fig(fig2, "fig02_scatter_eci_bioeci", width = 10, height = 7.5)

# ============================================================================
# FIG 3 — World map of rank change 2017→latest
# ============================================================================

cat("Fig 3: World map of rank change 2017→", last_year, "\n", sep = "")

ranks_first_last <- panel_v1 %>%
  filter(year %in% c(2017, last_year)) %>%
  select(iso3, year, rank) %>%
  pivot_wider(names_from = year, values_from = rank, names_prefix = "rank_") %>%
  filter(!is.na(iso3)) %>%
  mutate(rank_change = rank_2017 - .data[[paste0("rank_", last_year)]])

world_change <- world %>% left_join(ranks_first_last, by = c("iso_a3" = "iso3"))
world_change$rank_change_capped <- pmax(pmin(world_change$rank_change, 50), -50)

fig3 <- ggplot(world_change) +
  geom_sf(aes(fill = rank_change_capped), color = "grey60", linewidth = 0.15) +
  scale_fill_gradient2(
    low = journal_colors$secondary,
    mid = "grey92",
    high = journal_colors$highlight,
    midpoint = 0, na.value = "grey85",
    name = "Rank change",
    breaks = c(-50, -25, 0, 25, 50),
    labels = c("≤ -50\n(decline)", "-25", "0", "+25", "≥ +50\n(rise)"),
    limits = c(-50, 50)
  ) +
  labs(
    title = paste0("Change in BioECI ranking, 2017–", last_year),
    subtitle = "Green: countries that climbed in the global ranking. Red: countries that declined.",
    caption = "Rank change capped at [-50, +50] for visualization. Source: authors' calculations using BACI."
  ) +
  theme_journal_map() +
  theme(legend.position = "bottom",
        legend.key.width = unit(2.2, "cm"),
        legend.key.height = unit(0.35, "cm"))

save_fig(fig3, "fig03_world_map_rank_change", width = 11, height = 6.5)

# ============================================================================
# FIG 4 — Latin America trajectories
# ============================================================================

cat("Fig 4: Latin America trajectories\n")

latam_traj <- latam_v1 %>%
  filter(!is.na(rank)) %>%
  mutate(country_name = country_name_translate(country_name),
         is_colombia = country_name == "Colombia",
         color_group = case_when(
           country_name == "Colombia" ~ "Colombia",
           country_name %in% c("Uruguay", "Chile", "Argentina") ~ "Southern Cone",
           country_name %in% c("Peru", "Ecuador", "Venezuela") ~ "Andean",
           TRUE ~ "Other LATAM"
         ))

labels_end <- latam_traj %>% filter(year == last_year) %>% arrange(rank)

fig4 <- ggplot(latam_traj,
               aes(x = year, y = rank, group = country_name, color = color_group)) +
  geom_line(aes(linewidth = is_colombia, alpha = is_colombia)) +
  geom_point(aes(size = is_colombia, alpha = is_colombia)) +
  geom_text_repel(
    data = labels_end, aes(label = country_name),
    nudge_x = 0.3, hjust = 0, size = 3, family = "serif",
    direction = "y", segment.size = 0.3, segment.color = "grey60",
    segment.alpha = 0.5, seed = 42
  ) +
  scale_y_reverse(breaks = pretty_breaks(n = 8)) +
  scale_x_continuous(breaks = 2017:last_year, expand = expansion(mult = c(0.02, 0.18))) +
  scale_color_manual(values = c(
    "Colombia" = journal_colors$secondary,
    "Southern Cone" = journal_colors$highlight,
    "Andean" = journal_colors$diverge_low,
    "Other LATAM" = journal_colors$primary
  )) +
  scale_linewidth_manual(values = c(`TRUE` = 1.4, `FALSE` = 0.7), guide = "none") +
  scale_size_manual(values = c(`TRUE` = 3, `FALSE` = 1.5), guide = "none") +
  scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.75), guide = "none") +
  labs(
    x = "Year",
    y = "World ranking in BioECI",
    title = "Latin America in the BioECI, 2017–2024",
    subtitle = "Colombia and the Andean countries decline while the Southern Cone holds higher positions",
    caption = "Y-axis reversed (top = better rank). Source: authors' calculations using BACI.",
    color = NULL
  ) +
  theme_journal() +
  theme(legend.position = "top")

save_fig(fig4, "fig04_latam_trajectories", width = 10.5, height = 7)

# ============================================================================
# FIG 5 — Latin America bump chart
# ============================================================================

cat("Fig 5: Latin America bump chart\n")

latam_internal <- latam_v1 %>%
  filter(!is.na(bioeci)) %>%
  mutate(country_name = country_name_translate(country_name)) %>%
  group_by(year) %>%
  mutate(rank_latam = rank(-bioeci, ties.method = "min")) %>%
  ungroup()

latam_palette <- c(
  "Colombia" = journal_colors$secondary,
  "Uruguay" = "#2E7D32",
  "Chile" = "#43a047",
  "Argentina" = "#66bb6a",
  "Mexico" = "#f9a825",
  "Brazil" = "#fbc02d",
  "Paraguay" = "#9e9d24",
  "Peru" = "#7b1fa2",
  "Ecuador" = "#5e35b1",
  "Venezuela" = "#283593",
  "Bolivia" = "#1565c0",
  "Costa Rica" = "#00838f",
  "Dominican Republic" = "#00695c",
  "Guatemala" = "#6d4c41",
  "Panama" = "#4e342e"
)

fig5 <- ggplot(latam_internal,
                aes(x = year, y = rank_latam, color = country_name))

if (has_ggbump) {
  fig5 <- fig5 + ggbump::geom_bump(linewidth = 1.2, smooth = 8)
} else {
  # Fallback: use geom_line with monotone interpolation for smooth curves
  fig5 <- fig5 + geom_line(linewidth = 1.2)
}

fig5 <- fig5 +
  geom_point(size = 3) +
  geom_text(
    data = latam_internal %>% filter(year == last_year),
    aes(label = country_name),
    hjust = -0.1, size = 3, family = "serif"
  ) +
  geom_text(
    data = latam_internal %>% filter(year == 2017),
    aes(label = country_name),
    hjust = 1.1, size = 3, family = "serif"
  ) +
  scale_y_reverse(breaks = 1:15) +
  scale_x_continuous(breaks = 2017:last_year,
                     expand = expansion(mult = c(0.18, 0.18))) +
  scale_color_manual(values = latam_palette, guide = "none") +
  labs(
    x = "Year",
    y = "Internal Latin American ranking",
    title = "Relative positioning within Latin America, 2017–2024",
    subtitle = ifelse(has_ggbump,
                       "Ranking recomputed only among the 15 Latin American countries.",
                       "Ranking recomputed only among the 15 Latin American countries (line plot — bump chart unavailable)."),
    caption = "Y-axis reversed. Crossings show relative repositioning."
  ) +
  theme_journal()

save_fig(fig5, "fig05_latam_bump", width = 12, height = 7.5)

# ============================================================================
# FIG 6 — Top products gaining/losing complexity
# ============================================================================

cat("Fig 6: Top products gaining/losing complexity\n")

prod_v1 <- panel_product %>% filter(version == "V1")

prod_changes <- prod_v1 %>%
  filter(year %in% c(2017, last_year)) %>%
  select(product, description, year, pci) %>%
  pivot_wider(names_from = year, values_from = pci, names_prefix = "pci_") %>%
  filter(!is.na(.data[["pci_2017"]]),
         !is.na(.data[[paste0("pci_", last_year)]])) %>%
  mutate(pci_change = .data[[paste0("pci_", last_year)]] - .data[["pci_2017"]])

top_up <- prod_changes %>% arrange(desc(pci_change)) %>% head(10) %>%
  mutate(direction = "Gained complexity")
top_down <- prod_changes %>% arrange(pci_change) %>% head(10) %>%
  mutate(direction = "Lost complexity")

products_to_plot <- bind_rows(top_up, top_down) %>%
  mutate(
    # Cleaner truncation: cut on first phrase break or at 60 chars
    description_short = ifelse(nchar(description) > 60,
                                paste0(substr(description, 1, 57), "..."),
                                description),
    label = paste0(product, " — ", description_short),
    label = factor(label, levels = label[order(pci_change)])
  )

fig6 <- ggplot(products_to_plot,
               aes(x = pci_change, y = label, fill = direction)) +
  geom_col(alpha = 0.9, color = "grey25", linewidth = 0.2) +
  geom_vline(xintercept = 0, color = "grey50") +
  scale_fill_manual(values = c("Gained complexity" = journal_colors$highlight,
                                "Lost complexity" = journal_colors$secondary)) +
  labs(
    x = paste0("Change in PCI (2017 → ", last_year, ")"),
    y = NULL,
    title = paste0("Bio-based products with the largest changes in complexity, 2017–", last_year),
    subtitle = "Product Complexity Index: high = few countries can produce it competitively",
    caption = "Top 10 risers and Top 10 fallers. Definition V1.",
    fill = NULL
  ) +
  theme_journal() +
  theme(legend.position = "top",
        axis.text.y = element_text(size = 8.5))

save_fig(fig6, "fig06_product_complexity_change", width = 12, height = 8.5)

# ============================================================================
# FIG 7 — Bio-diversity Colombia vs peers
# ============================================================================

cat("Fig 7: Bio-diversity Colombia vs peers\n")

peers <- c("Colombia", "Mexico", "Brazil", "Peru", "Chile", "Uruguay",
           "Argentina", "Ecuador")

diversity_df <- panel_v1 %>%
  mutate(country_name = country_name_translate(country_name)) %>%
  filter(country_name %in% peers, !is.na(diversity))

peer_palette <- c(
  "Colombia" = journal_colors$secondary,
  "Uruguay" = "#2E7D32",
  "Chile" = "#43a047",
  "Argentina" = "#66bb6a",
  "Mexico" = "#f9a825",
  "Brazil" = "#fbc02d",
  "Peru" = "#7b1fa2",
  "Ecuador" = "#283593"
)

fig7 <- ggplot(diversity_df,
               aes(x = year, y = diversity, color = country_name,
                   size = country_name == "Colombia")) +
  geom_line(aes(linewidth = country_name == "Colombia")) +
  geom_point() +
  geom_text_repel(
    data = diversity_df %>% filter(year == last_year),
    aes(label = country_name),
    nudge_x = 0.3, hjust = 0, size = 3, family = "serif",
    direction = "y", segment.alpha = 0.5, seed = 42
  ) +
  scale_size_manual(values = c(`TRUE` = 3, `FALSE` = 1.5), guide = "none") +
  scale_linewidth_manual(values = c(`TRUE` = 1.4, `FALSE` = 0.7), guide = "none") +
  scale_x_continuous(breaks = 2017:last_year,
                     expand = expansion(mult = c(0.02, 0.18))) +
  scale_color_manual(values = peer_palette, guide = "none") +
  labs(
    x = "Year",
    y = "Number of bio products with RCA ≥ 1",
    title = "Bioeconomic diversity: Colombia vs Latin American peers",
    subtitle = "Number of bio-based products in which the country has revealed comparative advantage",
    caption = "Source: authors' calculations using BACI (CEPII)."
  ) +
  theme_journal()

save_fig(fig7, "fig07_diversity_colombia_peers", width = 10.5, height = 6.5)

# ============================================================================
# FIG 8 — Composition of Colombia's bio-export basket (treemap)
# ============================================================================

cat("Fig 8: Composition of Colombia's bio-export basket\n")

is_bio_basket <- (substr(trade_last$k, 1, 2) %in% v1_chapters) |
  (trade_last$k %in% v1_specific)

col_bio <- trade_last[i == col_code & is_bio_basket, ]
col_bio_agg <- col_bio[, .(value_USD = sum(v) * 1000), by = .(product = k)]
col_bio_agg <- col_bio_agg[order(-value_USD)]

prod_pci_last <- prod_v1[year == last_year, .(product, pci)]
col_bio_agg <- merge(col_bio_agg, prod_pci_last, by = "product", all.x = TRUE)
col_bio_agg <- merge(col_bio_agg, prod_desc, by = "product", all.x = TRUE)

col_top25 <- col_bio_agg %>%
  arrange(desc(value_USD)) %>%
  head(25) %>%
  mutate(
    description_short = ifelse(nchar(description) > 50,
                                paste0(substr(description, 1, 47), "..."),
                                description),
    label = paste0(description_short, "\n(", product, ")\nUSD ",
                   format(round(value_USD/1e6, 0), big.mark = ","), "M\nPCI=",
                   round(pci, 2))
  )

fig8 <- ggplot(col_top25, aes(area = value_USD, fill = pci, label = label)) +
  geom_treemap(color = "white", linewidth = 1.5) +
  geom_treemap_text(color = "white", place = "centre",
                     reflow = TRUE, size = 9, family = "serif", fontface = "bold") +
  scale_fill_gradient2(
    low = journal_colors$secondary, mid = "grey88",
    high = journal_colors$highlight, midpoint = 0,
    na.value = "grey80", name = "PCI"
  ) +
  labs(
    title = paste0("Colombia's bio-export basket, ", last_year),
    subtitle = "Top 25 bio-based products by export value. Size = export value; colour = product complexity (PCI).",
    caption = "Green = sophisticated product (high PCI); red = low complexity. Source: BACI (CEPII)."
  ) +
  theme_journal_map() +
  theme(legend.position = "bottom",
        legend.key.width = unit(2.2, "cm"),
        legend.key.height = unit(0.35, "cm"))

save_fig(fig8, "fig08_colombia_bio_basket", width = 12, height = 8)

# ============================================================================
# FIG 9–12 — BIO-PRODUCT SPACE (NETWORK GRAPHS)
# ============================================================================

cat("\n[3/4] Building bio-product space (network graphs)...\n")

build_bio_network <- function(cp_data, chapters_set, specific_set,
                              min_country_exports = 1e3,
                              min_product_exports = 1e3) {
  cp_data <- copy(cp_data)
  cp_data[, is_bio := is_biobased_v(product, chapters_set, specific_set)]
  cp_bio <- cp_data[is_bio == TRUE]

  M <- dcast(cp_bio, country ~ product, value.var = "value", fill = 0)
  countries_v <- M$country
  M <- as.matrix(M[, -1])
  rownames(M) <- as.character(countries_v)
  M <- M[rowSums(M) >= min_country_exports,
         colSums(M) >= min_product_exports, drop = FALSE]

  Yc <- rowSums(M); Yp <- colSums(M); Y_total <- sum(M)
  R <- (M / Yc) / matrix(Yp / Y_total, nrow = nrow(M), ncol = ncol(M), byrow = TRUE)
  Mb <- (R >= 1) * 1
  Mb <- Mb[rowSums(Mb) > 0, colSums(Mb) > 0, drop = FALSE]

  ubiquity <- colSums(Mb)
  cooccur <- t(Mb) %*% Mb
  P_p_given_q <- cooccur / matrix(ubiquity, nrow = ncol(Mb), ncol = ncol(Mb), byrow = TRUE)
  P_q_given_p <- cooccur / matrix(ubiquity, nrow = ncol(Mb), ncol = ncol(Mb), byrow = FALSE)
  proximity <- pmin(P_p_given_q, P_q_given_p)
  diag(proximity) <- 0

  list(M_binary = Mb, proximity = proximity, products = colnames(Mb))
}

cat("  Computing V1 network...\n")
net_v1 <- build_bio_network(cp_last, v1_chapters, v1_specific)

cat("  Computing V5 network...\n")
net_v5 <- build_bio_network(cp_last, v5_chapters, v1_specific)

filter_network_edges <- function(prox_matrix, threshold = 0.40, max_edges = 2500,
                                  target_edges = NULL) {
  # Adaptive thresholding: for large product spaces, lower the threshold so
  # we still get a visible network. The MST guarantees connectivity; we add
  # the strongest non-MST edges up to max_edges.
  prod_names <- rownames(prox_matrix)
  n_products <- length(prod_names)

  edges_full <- as.data.frame(as.table(prox_matrix))
  colnames(edges_full) <- c("from", "to", "weight")
  edges_full$from <- as.character(edges_full$from)
  edges_full$to <- as.character(edges_full$to)
  edges_full <- edges_full[edges_full$weight > 0 & edges_full$from < edges_full$to, ]

  if (nrow(edges_full) == 0) return(data.frame(from = character(0),
                                                 to = character(0),
                                                 weight = numeric(0)))

  # Build MST first to ensure connectivity
  g_full <- graph_from_data_frame(edges_full, directed = FALSE,
                                   vertices = data.frame(name = prod_names))
  E(g_full)$weight <- edges_full$weight
  g_neg <- g_full
  E(g_neg)$weight <- -E(g_full)$weight
  mst_g <- mst(g_neg, weights = E(g_neg)$weight)
  mst_edges <- as_data_frame(mst_g, what = "edges")
  mst_edges$weight <- abs(mst_edges$weight)
  mst_edges$from <- as.character(mst_edges$from)
  mst_edges$to <- as.character(mst_edges$to)

  # Adaptive threshold: aim for ~1.5x to 2x as many edges as nodes
  # (a typical product-space density in Hidalgo's literature)
  if (is.null(target_edges)) target_edges <- min(max_edges, 2 * n_products)

  # Add non-MST edges in order of weight until we hit target
  thr_edges <- edges_full[edges_full$weight >= threshold, ]
  thr_edges <- thr_edges[order(-thr_edges$weight), ]

  combined <- unique(rbind(
    mst_edges[, c("from", "to", "weight")],
    thr_edges[, c("from", "to", "weight")]
  ))

  if (nrow(combined) > target_edges) {
    # Keep MST edges + top-weighted edges up to target
    mst_set <- paste(mst_edges$from, mst_edges$to, sep = "|")
    combined$key <- paste(combined$from, combined$to, sep = "|")
    is_mst <- combined$key %in% mst_set
    mst_part <- combined[is_mst, ]
    non_mst <- combined[!is_mst, ]
    non_mst <- non_mst[order(-non_mst$weight), ]
    keep_n <- max(0, target_edges - nrow(mst_part))
    combined <- rbind(mst_part, head(non_mst, keep_n))
    combined$key <- NULL
  }

  cat(sprintf("    Network filtered: %d nodes, %d edges (MST + top by proximity)\n",
              n_products, nrow(combined)))
  combined
}

plot_bio_network <- function(net_obj, title_text, subtitle_text,
                              highlight_country_code = NULL, layout_seed = 42,
                              edge_threshold = 0.40) {
  prod_list <- net_obj$products
  Mb <- net_obj$M_binary
  prox <- net_obj$proximity

  edges <- filter_network_edges(prox, threshold = edge_threshold)

  ubiquity <- colSums(Mb)
  trade_by_prod <- cp_last[product %in% prod_list, .(total_value = sum(value)), by = .(product)]
  setkey(trade_by_prod, product)

  node_df <- data.frame(
    name = prod_list,
    chapter = substr(prod_list, 1, 2),
    ubiquity = unname(ubiquity),
    stringsAsFactors = FALSE
  )
  node_df$total_value <- trade_by_prod[node_df$name, total_value]
  node_df$total_value[is.na(node_df$total_value)] <- 1

  if (!is.null(highlight_country_code)) {
    country_row <- as.character(highlight_country_code)
    if (country_row %in% rownames(Mb)) {
      country_rca <- Mb[country_row, ]
      node_df$has_rca <- country_rca[node_df$name] == 1
    } else {
      node_df$has_rca <- FALSE
    }
  } else {
    node_df$has_rca <- TRUE
  }

  node_df$sector <- case_when(
    node_df$chapter %in% c("01","02","03","04","05") ~ "Animal products",
    node_df$chapter %in% c("06","07","08","09","10","11","12","13","14") ~ "Vegetable products",
    node_df$chapter == "15" ~ "Fats & oils",
    node_df$chapter %in% c("16","17","18","19","20","21","22","23","24") ~ "Processed foods",
    node_df$chapter %in% c("41","42","43") ~ "Hides & leather",
    node_df$chapter %in% c("44","45","46") ~ "Wood & cork",
    node_df$chapter %in% c("47","48","49") ~ "Pulp & paper",
    node_df$chapter %in% c("50","51","52","53") ~ "Natural textiles",
    TRUE ~ "Bio-chemicals & other"
  )

  g <- tbl_graph(nodes = node_df, edges = edges, directed = FALSE)

  sector_palette <- c(
    "Animal products" = "#c0504d",
    "Vegetable products" = "#2E7D32",
    "Fats & oils" = "#f9a825",
    "Processed foods" = "#e8a33d",
    "Hides & leather" = "#6d4c41",
    "Wood & cork" = "#5d4037",
    "Pulp & paper" = "#37474f",
    "Natural textiles" = "#7b1fa2",
    "Bio-chemicals & other" = "#1f4e79"
  )

  set.seed(layout_seed)

  # Use stress layout (better for large graphs); fall back to fr if it fails
  layout_used <- tryCatch({
    create_layout(g, layout = "stress")
  }, error = function(e) {
    cat("    stress layout failed, falling back to Fruchterman-Reingold\n")
    create_layout(g, layout = "fr")
  })

  if (is.null(highlight_country_code)) {
    p <- ggraph(layout_used) +
      geom_edge_link(alpha = 0.35, color = "grey50", edge_width = 0.3) +
      geom_node_point(aes(size = total_value, color = sector), alpha = 0.88) +
      scale_size_continuous(range = c(1.0, 6), trans = "sqrt", guide = "none") +
      scale_color_manual(values = sector_palette, name = "Sector")
  } else {
    p <- ggraph(layout_used) +
      geom_edge_link(alpha = 0.30, color = "grey55", edge_width = 0.3) +
      geom_node_point(aes(size = total_value, color = has_rca, alpha = has_rca)) +
      scale_size_continuous(range = c(1.0, 6), trans = "sqrt", guide = "none") +
      scale_color_manual(values = c(`TRUE` = journal_colors$secondary,
                                     `FALSE` = "grey75"),
                         name = "Colombia\nRCA \u2265 1",
                         labels = c(`FALSE` = "No", `TRUE` = "Yes")) +
      scale_alpha_manual(values = c(`TRUE` = 1, `FALSE` = 0.55), guide = "none")
  }

  p <- p +
    labs(
      title = title_text,
      subtitle = subtitle_text,
      caption = sprintf("Edges: maximum spanning tree + top edges by proximity. Layout: stress-based force-directed. Source: authors' calculations using BACI %d.",
                        last_year)
    ) +
    theme_journal_network() +
    theme(legend.position = "right",
          legend.key.size = unit(0.8, "lines"))

  p
}

cat("Fig 9: Bio-product space V1 (broad bioeconomy)\n")
fig9 <- plot_bio_network(
  net_v1,
  title_text = paste0("Bio-product space, broad definition (V1), ", last_year),
  subtitle_text = "Each node is a bio-based product (HS6); edges connect products commonly co-exported with comparative advantage. Colour = HS sector.",
  highlight_country_code = NULL
)
save_fig(fig9, "fig09_bio_product_space_V1", width = 11, height = 8)

cat("Fig 10: Bio-product space V1 — Colombia highlighted\n")
fig10 <- plot_bio_network(
  net_v1,
  title_text = paste0("Colombia's position in the broad bio-product space (V1), ", last_year),
  subtitle_text = "Red nodes: products in which Colombia has revealed comparative advantage (RCA \u2265 1). Grey nodes: products outside Colombia's competitive basket.",
  highlight_country_code = col_code
)
save_fig(fig10, "fig10_bio_product_space_V1_colombia", width = 11, height = 8)

cat("Fig 11: Bio-product space V5 (manufactured bioeconomy)\n")
fig11 <- plot_bio_network(
  net_v5,
  title_text = paste0("Bio-product space, manufactured definition (V5), ", last_year),
  subtitle_text = "Restricted to processed bioeconomy: foods, wood, paper, textiles, bio-chemicals (excludes raw agricultural products).",
  highlight_country_code = NULL
)
save_fig(fig11, "fig11_bio_product_space_V5", width = 11, height = 8)

cat("Fig 12: Bio-product space V5 — Colombia highlighted\n")
fig12 <- plot_bio_network(
  net_v5,
  title_text = paste0("Colombia's position in the manufactured bio-product space (V5), ", last_year),
  subtitle_text = "Red nodes: manufactured bio-products in which Colombia has revealed comparative advantage.",
  highlight_country_code = col_code
)
save_fig(fig12, "fig12_bio_product_space_V5_colombia", width = 11, height = 8)

# ============================================================================
# FIG 13 — LATAM choropleth, BioECI in latest year
# ============================================================================

cat("\n[4/4] Generating regional LATAM maps...\n")
cat("Fig 13: LATAM choropleth, BioECI", last_year, "\n")

latam_iso <- c("MEX", "GTM", "BLZ", "SLV", "HND", "NIC", "CRI", "PAN",
               "DOM", "HTI", "CUB", "JAM", "TTO", "BRB",
               "COL", "VEN", "GUY", "SUR", "ECU", "PER", "BOL", "PRY",
               "URY", "ARG", "CHL", "BRA")

latam_world <- world %>%
  filter(iso_a3 %in% latam_iso) %>%
  left_join(bioeci_last, by = c("iso_a3" = "iso3"))

latam_centroids <- st_centroid(latam_world)
latam_centroids_df <- latam_centroids %>%
  mutate(lon = st_coordinates(.)[, 1],
         lat = st_coordinates(.)[, 2]) %>%
  st_drop_geometry() %>%
  filter(!is.na(BioECI))

fig13 <- ggplot(latam_world) +
  geom_sf(aes(fill = BioECI), color = "grey30", linewidth = 0.3) +
  geom_text_repel(
    data = latam_centroids_df,
    aes(x = lon, y = lat, label = paste0(name_long, "\n(", round(BioECI, 2), ")")),
    size = 3, family = "serif",
    color = "grey15", bg.color = "white", bg.r = 0.15,
    max.overlaps = 30, seed = 42
  ) +
  scale_fill_gradient2(
    low = journal_colors$diverge_low,
    mid = "grey92",
    high = journal_colors$diverge_high,
    midpoint = 0, na.value = "grey85",
    name = "BioECI"
  ) +
  coord_sf(xlim = c(-118, -34), ylim = c(-56, 33), expand = FALSE) +
  labs(
    title = paste0("Bioeconomic Complexity in Latin America, ", last_year),
    subtitle = "BioECI values for 26 Latin American and Caribbean countries (V1 definition)",
    caption = "Values in parentheses are the country's BioECI in z-score units. Source: BACI (CEPII)."
  ) +
  theme_journal_map() +
  theme(legend.position = "bottom",
        legend.key.width = unit(2.5, "cm"),
        legend.key.height = unit(0.35, "cm"))

save_fig(fig13, "fig13_latam_choropleth", width = 9, height = 11)

# ============================================================================
# FIG 14 — LATAM map with arrows of rank change
# ============================================================================

cat("Fig 14: LATAM map with arrows of rank change 2017→", last_year, "\n", sep = "")

latam_change <- ranks_first_last %>%
  filter(iso3 %in% latam_iso) %>%
  mutate(rank_change_capped = pmax(pmin(rank_change, 50), -50))

latam_world_change <- world %>%
  filter(iso_a3 %in% latam_iso) %>%
  left_join(latam_change, by = c("iso_a3" = "iso3"))

latam_arrows <- st_centroid(latam_world_change) %>%
  mutate(lon = st_coordinates(.)[, 1],
         lat = st_coordinates(.)[, 2]) %>%
  st_drop_geometry() %>%
  filter(!is.na(rank_change)) %>%
  mutate(
    arrow_length = scales::rescale(abs(rank_change),
                                    to = c(2, 8),
                                    from = c(0, max(abs(rank_change), na.rm = TRUE))),
    lat_end = lat + ifelse(rank_change > 0, arrow_length, -arrow_length),
    lon_end = lon,
    arrow_color = ifelse(rank_change > 0, "improved", "declined"),
    label = paste0(name_long, "\n", ifelse(rank_change >= 0, "+", ""), rank_change)
  )

fig14 <- ggplot(latam_world_change) +
  geom_sf(fill = "grey92", color = "grey50", linewidth = 0.3) +
  geom_segment(
    data = latam_arrows,
    aes(x = lon, y = lat, xend = lon_end, yend = lat_end, color = arrow_color),
    arrow = arrow(length = unit(0.25, "cm"), type = "closed"),
    linewidth = 1
  ) +
  geom_point(
    data = latam_arrows,
    aes(x = lon, y = lat, color = arrow_color),
    size = 2.5
  ) +
  geom_text_repel(
    data = latam_arrows,
    aes(x = lon_end, y = lat_end, label = label, color = arrow_color),
    size = 2.8, family = "serif", fontface = "bold",
    bg.color = "white", bg.r = 0.15,
    max.overlaps = 30, seed = 42, segment.alpha = 0.4
  ) +
  scale_color_manual(values = c("improved" = journal_colors$highlight,
                                 "declined" = journal_colors$secondary),
                     labels = c("improved" = "Climbed in ranking",
                                "declined" = "Declined in ranking"),
                     name = NULL) +
  coord_sf(xlim = c(-118, -34), ylim = c(-56, 33), expand = FALSE) +
  labs(
    title = paste0("Change in BioECI ranking, Latin America 2017–", last_year),
    subtitle = "Arrow length proportional to |rank change|, capped at 50. Numbers next to country names indicate exact change.",
    caption = "Positive values = country climbed in the world ranking. Source: authors' calculations using BACI."
  ) +
  theme_journal_map() +
  theme(legend.position = "bottom")

save_fig(fig14, "fig14_latam_arrows", width = 9, height = 11)

# ============================================================================
# CLOSING
# ============================================================================

cat("\n", strrep("=", 70), "\n", sep = "")
cat("\u2713 ALL FIGURES GENERATED\n")
cat(strrep("=", 70), "\n", sep = "")
cat("Folder:", FIG_DIR, "\n\n")
for (f in sort(list.files(FIG_DIR))) cat("  -", f, "\n")
cat("\nEach figure available in PNG (300 dpi) and PDF (vector).\n")
