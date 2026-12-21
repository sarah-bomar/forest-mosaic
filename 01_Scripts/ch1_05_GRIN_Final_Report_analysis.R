#' @title JFSP Final Report Figures and Summary Statistics
#' @date 12-21-26

# 0. SETUP ----
library(tidyverse)
library(here)

res_dir <- here("02_Data/processed/ch1_agu_poster")
out_dir <- here("02_Data/processed/ch1_grin_report")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# 1. LOAD SAVED AGU OUTPUTS & METADATA
meta <- read_csv(here("02_Data/metadata/ch1_site_metadata.csv"), show_col_types = FALSE) |>
  transmute(
    pair = Site,
    burn_year = Year,
    years_since_burn = 2026 - Year,
    burn_area_ha = parse_number(`Burn Unit Area`)
  )
head(meta)

pair_order <- meta |> arrange(years_since_burn, burn_area_ha) |> pull(pair)

unit_contrasts <- read_csv(file.path(res_dir, "unit_contrasts.csv"), show_col_types = FALSE)
pair_summary   <- read_csv(file.path(res_dir, "pair_summary.csv"), show_col_types = FALSE)
xcheck         <- read_csv(file.path(res_dir, "grid_transect_crosscheck.csv"), show_col_types = FALSE)

# 2. LOAD MASTER WITH THE SAME QA RULES AS USED FOR AGU
gc_cols <- c("bare_soil", "leaf_litter", "native_forbs", "native_grasses", "ferns",
             "herb_total", "woody_mesic", "woody_pyrophytic", "woody_conifer",
             "invasive", "live_tree", "moss_lichen", "rock")
gc_all <- c(gc_cols, "gc_hill_q0", "gc_hill_q1", "gc_hill_q2")

master <- read_csv(here("02_Data/processed/ch1_vars_master.csv"), show_col_types = FALSE) |>
  mutate(
    site = str_extract(Plot_ID, "^[A-Z]+"),
    design = if_else(str_detect(Plot_ID, "^[A-Z]+_[BU]G_"), "grid", "transect"),
    trt = str_match(Plot_ID, "^[A-Z]+_([BU])")[, 2],
    unit_num = if_else(design == "transect",
                       str_match(Plot_ID, "^[A-Z]+_[BU](\\d+)-")[, 2], NA_character_),
    unit = if_else(design == "transect", paste0(site, "_", trt, unit_num), NA_character_),
    pair = if_else(site == "SHCP", paste0("SHCP", unit_num), site),
    across(c(mid_total, mid_pyro, mid_mesic, mid_conifer),
           ~ .x / (pi * 9) * 10000, .names = "{.col}_surf"),
    gc_missing_reason = case_when(
      Plot_ID == "FINZ_U1-2-6" ~ "photo_lost",
      not_identifiable > 0.20 ~ "not_identifiable_gt20",
      .default = NA_character_
    ),
    across(all_of(gc_all), ~ if_else(!is.na(gc_missing_reason), NA_real_, .x)),
    # Total living vegetation ground cover (all 8 living functional groups)
    veg_total = herb_total + invasive + woody_pyrophytic + woody_mesic + woody_conifer + moss_lichen
  )

stopifnot(nrow(master) == 305)

# 10 report metrics (6 AGU core + 3 separated ground-cover groups + total vegetation cover)
report_metrics <- c(
  "duff_depth_cm",
  "leaf_litter",
  "mid_total_surf",
  "DIFN",
  "Mg_ha_woody_total",
  "veg_total",         # Total living vegetation cover (incl. moss/lichen)
  "herb_total",        # Native herbaceous (forbs + grasses + ferns)
  "invasive",          # Invasive cover
  "woody_pyrophytic",  # Pyrophytic regeneration
  "woody_mesic"        # Mesophytic regeneration
)

pp_metrics <- c("leaf_litter", "veg_total", "herb_total", "invasive", "woody_pyrophytic", "woody_mesic")
scl <- \(m) if_else(m %in% pp_metrics, 100, 1)

# 3. REGIONAL BASELINE STATISTICS
analysis_a1_regional <- master |>
  pivot_longer(all_of(report_metrics), names_to = "metric", values_to = "value") |>
  mutate(value = value * scl(metric)) |>
  summarise(
    n_valid = sum(!is.na(value)),
    median  = round(median(value, na.rm = TRUE), 2),
    iqr     = round(IQR(value, na.rm = TRUE), 2),
    min     = round(min(value, na.rm = TRUE), 2),
    max     = round(max(value, na.rm = TRUE), 2),
    .by = metric
  ) |>
  arrange(match(metric, report_metrics))

cat("\n--- ANALYSIS A1: REGIONAL BASELINE (n = 305; cover in %) ---\n")
print(analysis_a1_regional, n = Inf)
write_csv(analysis_a1_regional, file.path(out_dir, "analysis_a1_regional_n305.csv"))

# 4. 6 PAIRED UNIT TABLE WITH RAW DELTAS AND CONFIDENCE INTERVALS
unit_contrasts <- master |>
  filter(design == "transect") |>
  pivot_longer(all_of(report_metrics), names_to = "metric") |>
  summarise(mean = mean(value, na.rm = TRUE), .by = c(pair, trt, metric)) |>
  pivot_wider(id_cols = c(pair, metric), names_from = trt, values_from = mean, names_prefix = "mean_") |>
  mutate(contrast = mean_B - mean_U)

analysis_a2_pair_table <- unit_contrasts |>
  mutate(delta = round(contrast * scl(metric), 2)) |>
  select(pair, metric, delta) |>
  pivot_wider(names_from = metric, values_from = delta) |>
  left_join(meta |> select(pair, burn_year, burn_area_ha), by = "pair") |>
  select(pair, burn_year, burn_area_ha, all_of(report_metrics)) |>
  arrange(match(pair, pair_order))

cat("\n--- ANALYSIS A2: 6-PAIR RAW DELTAS (Burned - Unburned; cover in pp) ---\n")
print(analysis_a2_pair_table, n = Inf)
write_csv(analysis_a2_pair_table, file.path(out_dir, "analysis_a2_pair_deltas.csv"))

# Standardized contrasts (SD of the 12 unit means, exact F2 math)
unit_sd <- unit_contrasts |>
  pivot_longer(c(mean_B, mean_U), values_to = "v") |>
  summarise(sd_units = sd(v, na.rm = TRUE), .by = metric)

analysis_a2_std <- unit_contrasts |>
  left_join(unit_sd, by = "metric") |>
  mutate(z = contrast / sd_units) |>
  summarise(
    n_pairs  = n(),
    k_neg    = sum(contrast < 0),
    k_pos    = sum(contrast > 0),
    mean_z   = round(mean(z), 3),
    lo90     = round(mean(z) - qt(0.950, n() - 1) * sd(z) / sqrt(n()), 3),
    hi90     = round(mean(z) + qt(0.950, n() - 1) * sd(z) / sqrt(n()), 3),
    lo95     = round(mean(z) - qt(0.975, n() - 1) * sd(z) / sqrt(n()), 3),
    hi95     = round(mean(z) + qt(0.975, n() - 1) * sd(z) / sqrt(n()), 3),
    .by = metric
  ) |>
  arrange(match(metric, report_metrics))

cat("\n--- ANALYSIS A2: STANDARDIZED CONTRASTS (90% & 95% t-CIs, df = 5) ---\n")
print(analysis_a2_std, n = Inf)
write_csv(analysis_a2_std, file.path(out_dir, "analysis_a2_std_contrasts.csv"))

# 5. GRID VS TRANSECT CONCORDANCE CHECK
xcheck_metrics <- c(
  "duff_depth_cm", "mid_total_surf", "leaf_litter", "DIFN",
  "veg_total", "herb_total", "invasive", "woody_pyrophytic", "woody_mesic"
)

xcheck_expanded <- master |>
  filter(site %in% c("DANS", "WARR")) |>
  pivot_longer(all_of(xcheck_metrics), names_to = "metric") |>
  summarise(
    mean = mean(value, na.rm = TRUE),
    n = sum(!is.na(value)),
    .by = c(design, site, trt, metric)
  ) |>
  pivot_wider(id_cols = c(design, site, metric), names_from = trt, values_from = c(mean, n)) |>
  mutate(contrast = mean_B - mean_U) |>
  pivot_wider(id_cols = c(site, metric), names_from = design, values_from = c(contrast, n_B, n_U)) |>
  left_join(unit_sd, by = "metric") |>
  mutate(
    same_sign  = sign(contrast_grid) == sign(contrast_transect),
    z_grid     = contrast_grid / sd_units,
    z_transect = contrast_transect / sd_units,
    diff_g_t   = z_grid - z_transect
  )

cat("\n--- ANALYSIS B: GRID VS. TRANSECT BY SITE & METRIC ---\n")
print(
  xcheck_expanded |>
    transmute(
      site, metric,
      raw_grid = round(contrast_grid * scl(metric), 2),
      raw_tran = round(contrast_transect * scl(metric), 2),
      z_grid = round(z_grid, 2),
      z_tran = round(z_transect, 2),
      same_sign
    ),
  n = Inf
)

analysis_b_summary <- xcheck_expanded |>
  summarise(
    n_metrics   = n(),
    n_same_sign = sum(same_sign, na.rm = TRUE),
    n_diff_sign = sum(!same_sign, na.rm = TRUE),
    pearson_r   = round(cor(z_grid, z_transect, use = "complete.obs"), 3),
    mean_bias_z = round(mean(diff_g_t, na.rm = TRUE), 3),
    mae_z       = round(mean(abs(diff_g_t), na.rm = TRUE), 3),
    .by = site
  )

cat("\n--- ANALYSIS B: CONCORDANCE SUMMARY (DANS & WARR) ---\n")
print(analysis_b_summary, n = Inf)
write_csv(xcheck_expanded, file.path(out_dir, "analysis_b_grid_vs_transect_detail.csv"))
write_csv(analysis_b_summary, file.path(out_dir, "analysis_b_concordance_summary.csv"))