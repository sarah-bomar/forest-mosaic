#' @title AGU Poster Analysis
#' @date 11-25-26

# 0. SETUP ----
set.seed(829)
library(here)
library(tidyverse)
library(glmmTMB)
library(DHARMa)
library(sf)
library(ape)
library(randomForest)
library(writexl)

# create output directory if it doesn't exist
out_dir <- here("02_Data/processed/ch1_agu_poster")
if (!dir.exists(here("02_Data/processed/ch1_agu_poster"))) {
  dir.create(here("02_Data/processed/ch1_agu_poster"))
}

# Set file paths
master_path <- here("02_Data/processed/ch1_vars_master.csv")
site_metadata_path <- here("02_Data/metadata/ch1_site_metadata.csv")

# 0. LOAD DATA AND QA ----
meta <- read_csv(site_metadata_path) |> 
  transmute(
    pair = Site,
    burn_year = Year,
    years_since_burn = 2026 - Year,
    burn_area_ha = parse_number(`Burn Unit Area`)
  )

gc_cols <- c("bare_soil", "leaf_litter", "native_forbs", "native_grasses", "ferns", "herb_total", "woody_mesic", "woody_pyrophytic", "woody_conifer", "invasive", "live_tree", "moss_lichen", "rock")
gc_all <- c(gc_cols, "gc_hill_q0", "gc_hill_q1", "gc_hill_q2")

master <- read_csv(master_path) |> 
  mutate(
    site = str_extract(Plot_ID, "^[A-Z]+"),
    design = if_else(str_detect(Plot_ID, "^[A-Z]+_[BU]G_"), "grid", "transect"),
    trt = str_match(Plot_ID, "^[A-Z]+_([BU])")[, 2],
    unit_num = if_else(design == "transect",
                       str_match(Plot_ID, "^[A-Z]+_[BU](\\d+)-")[, 2], NA_character_),
    unit = if_else(design == "transect", paste0(site, "_", trt, unit_num), NA_character_),
    pair = if_else(site == "SHCP", paste0("SHCP", unit_num), site),
    across(c(mid_total, mid_pyro, mid_mesic, mid_conifer),
           ~ .x / (pi * 9) * 10000, .names = "{.col}_surf")
  ) |>
  left_join(meta, by = "pair") |> 

  # ! Change if further QA checks highlight different plots as missing data
  mutate(
    gc_missing_reason = case_when(
      Plot_ID == "FINZ_U1-2-6" ~ "photo_lost",
      not_identifiable > 0.20 ~ "not_identifiable_gt20",
      .default = NA_character_
    ),
    across(all_of(gc_all), ~ if_else(!is.na(gc_missing_reason), NA_real_, .x))
  ) |> 
  
  mutate(mid_missing_reason = case_when(
    Plot_ID == "SHCP_U1-4-2" ~ "field_error",
    design == "grid" & is.na(mid_total) ~ "grid_missing_unverified",
    .default = NA_character_
  ))

# Sanity Check: Make sure data loaded in correctly and that there are the same number of plots that you're expecting
stopifnot(
  nrow(master) == 305,
  sum(master$design == "transect") == 240,
  sum(master$design == "grid") == 65,
  n_distinct(master$unit, na.rm = TRUE) == 12
)

master |> 
  filter(design == "transect") |> 
  count(site, trt) |> 
  pivot_wider(names_from = trt, values_from = n)
# Expect B: DANS 24, FINZ 12, FTHI 12, SHCP 48, WARR 24
# Expect U: DANS 24, FINZ 24, FTHI 12, SHCP 36, WARR 24

# Check how many NA's there are by metric
metrics <- c("duff_depth_cm", "fuel_height_cm", "Mg_ha_woody_total", "Mg_ha_CWD_total", "leaf_litter", "bare_soil", "herb_total", "invasive", "woody_pyrophytic", "woody_mesic", "mid_total", "mid_pyro", "mid_mesic", "DIFN", "over_ba_pyro")

qa_na <- master |> 
  summarise(across(all_of(metrics), ~ sum(is.na(.x))), .by = design) |> 
  pivot_longer(-design, names_to = "metric", values_to = "n_na") |> 
  pivot_wider(names_from = design, values_from = n_na, names_prefix = "na_")
qa_na

# Check how many plots there are by unit
qa_units <- master |> 
  filter(design == "transect") |> 
  summarise(n_plots = n(),
    n_overstory = sum(!is.na(over_ba_total)),
    .by = c(pair, trt, unit))
qa_units

# Flag response variables that have a lot of zero values
qa_zero <- master |> 
  filter(design == "transect") |> 
  summarise(across(all_of(metrics), ~mean(.x == 0, na.rm = TRUE))) |> 
  pivot_longer(everything(), names_to = "metric", values_to = "zero_frac")
qa_zero

# NA plots to handle explicitly (data collection/input errors)
## Ground cover or midstory missing
master |> 
  filter(design == "transect", if_any(all_of(gc_cols), is.na)|is.na(mid_total)) |>
  mutate(n_gc_na = rowSums(across(all_of(gc_cols), is.na))) |>
  select(Plot_ID, n_gc_na, not_identifiable, mid_total)

## midstory NAs in more detail
master |>
  filter(Plot_ID == "SHCP_U1-4-2") |>
  select(Plot_ID, starts_with("mid_"), baf_imperial, over_ba_total)

qa_excluded <- master |>
  filter(!is.na(gc_missing_reason) | !is.na(mid_missing_reason)) |>
  select(Plot_ID, gc_missing_reason, mid_missing_reason)
qa_excluded

# Check how much the single plot with a 30 BAF prism moves the unit's mean basal area value (30 BAF is noisier than 10 BAF)
baf30_ids <- master |> filter(baf_imperial == 30) |> pull(Plot_ID)

qa_baf30 <- master |>
  filter(site == "WARR", !is.na(over_ba_total)) |>
  summarise(
    n_all = n(),
    pyro_all = mean(over_ba_pyro),
    pyro_excl = mean(over_ba_pyro[!Plot_ID %in% baf30_ids]),
    total_all = mean(over_ba_total),
    total_excl = mean(over_ba_total[!Plot_ID %in% baf30_ids]),
    .by = c(design, trt)
  )
qa_baf30

# Unidentifiable ground-cover points by site and treatment (FTHI warped photos are treated as authoritative)
qa_not_identifiable <- master |>
  filter(design == "transect") |>
  summarise(
    n = n(),
    n_gt20 = sum(not_identifiable > 0.20, na.rm = TRUE),
    max_ni = max(not_identifiable, na.rm = TRUE),
    median_ni = median(not_identifiable, na.rm = TRUE),
    .by = c(site, trt)
  )
qa_not_identifiable

# Within-pair covariate imbalances (how close the burned and unburned units are to each other with topography and soil)
cov_all <- c("elev", "northness", "eastness", "slope", "beers_aspect", "tpi", "twi", "pH", "P_Index", "K_Index", "Mg_Index", "Ca_Index", "B_kg_ha", "Mn_kg_ha", "Zn_kg_ha", "SO4S_kg_ha", "Buffer_pH", "P_sat_Pct", "CEC_meq_100g", "Base_Sat_Pct")

qa_cov_imbalance <- master |>
  filter(design == "transect") |>
  summarise(across(all_of(cov_all), ~ mean(.x, na.rm = TRUE)), .by = c(pair, trt)) |>
  pivot_longer(all_of(cov_all), names_to = "covariate") |>
  pivot_wider(names_from = trt, values_from = value) |>
  mutate(diff_B_minus_U = B - U) |>
  group_by(covariate) |>
  mutate(std_diff = diff_B_minus_U / sd(c(B, U), na.rm = TRUE)) |>
  ungroup() |>
  arrange(desc(abs(std_diff)))
qa_cov_imbalance
## Paired units differed in aspect and soil (e.g., northness in SHCP2; base saturation in FINZ); no covariate differed in a consistent direction across pairs. Soil values are unit composites.
# TODO phase 2.4: run covariate sensitivity for northness on duff and midstory with SHCP2 flagged. Should drop shcp2 and see wherther the 6/6 duff sign holds

# 1. UNIT-LEVEL ANALYSIS ----
## Unit Means ----
# Take transect plots and pivot the responses to long format (one row per plot and metric)
# Then, compute the mean, mix-max, and number of NA plots per unit and metric
unit_metrics <- c("duff_depth_cm", "fuel_height_cm", "Mg_ha_woody_total", "Mg_ha_CWD_total", "leaf_litter", "bare_soil", "herb_total", "invasive", "woody_pyrophytic", "woody_mesic", "mid_total_surf", "mid_pyro_surf", "mid_mesic_surf", "DIFN")


unit_means <- master |>
  filter(design == "transect") |>
  pivot_longer(all_of(unit_metrics), names_to = "metric") |>
  summarise(
    mean = mean(value, na.rm = TRUE),
    min = min(value, na.rm = TRUE),
    max = max(value, na.rm = TRUE),
    n_valid = sum(!is.na(value)),
    .by = c(pair, trt, unit, metric)
  )

# Widen by treatment and then compute the Burned-Unburned per pair with a direction symbol
unit_contrasts <- unit_means |>
  pivot_wider(id_cols = c(pair, metric), names_from = trt,
              values_from = c(mean, min, max, n_valid)) |>
  mutate(
    contrast = mean_B - mean_U,
    direction = case_when(contrast > 0 ~ "+", contrast < 0 ~ "-", .default = "0")
  ) |>
  left_join(meta |> select(pair, years_since_burn, burn_area_ha), by = "pair")

write_csv(unit_contrasts, file.path(out_dir, "unit_contrasts.csv"))
## double check that all duff depth is negative since this is a major poster claim
unit_contrasts |> filter(metric == "duff_depth_cm")

pair_summary <- unit_contrasts |>
  filter(!is.na(contrast)) |>
  summarise(
    n_pairs = n(),
    mean_contrast = mean(contrast),
    sd_contrast = sd(contrast),
    ci_half = qt(0.975, n_pairs - 1) * sd_contrast / sqrt(n_pairs),
    k_neg = sum(contrast < 0),
    k_pos = sum(contrast > 0),
    sign_p = binom.test(k_neg, k_neg + k_pos)$p.value,
    .by = metric
  ) |>
  mutate(
    ci_low = mean_contrast - ci_half,
    ci_high = mean_contrast + ci_half,
    ci_spans_zero = ci_low < 0 & ci_high > 0,
    wording = if_else(ci_spans_zero, "not detected", "consistent sign; CI excludes 0")
  ) |>
  arrange(sign_p)

write_csv(pair_summary, file.path(out_dir, "pair_summary.csv"))
pair_summary

## Precision Check ----

ci_levels <- c(0.80, 0.90, 0.95)

precision_levels <- pair_summary |>
  select(metric, n_pairs, mean_contrast, sd_contrast, k_neg, k_pos) |>
  mutate(
    se = sd_contrast / sqrt(n_pairs),
    p_t = 2 * pt(-abs(mean_contrast) / se, n_pairs - 1),
    max_ci_level = 1 - p_t
  ) |>
  crossing(level = ci_levels) |>
  mutate(
    ci_half = qt(1 - (1 - level) / 2, n_pairs - 1) * se,
    ci_ratio = ci_half / abs(mean_contrast),
    excludes_zero = ci_ratio < 1,
    n_needed = pmap_dbl(list(mean_contrast, sd_contrast, level), \(m, s, l) {
      n <- 3:200
      ok <- qt(1 - (1 - l) / 2, n - 1) * s / sqrt(n) < abs(m)
      if (any(ok)) min(n[ok]) else NA_real_
    })
  )

precision_levels |>
  select(metric, max_ci_level, level, ci_ratio, excludes_zero, n_needed) |>
  pivot_wider(names_from = level, values_from = c(ci_ratio, excludes_zero, n_needed)) |>
  arrange(desc(max_ci_level))

write_csv(precision_levels, file.path(out_dir, "precision_levels.csv"))
precision_levels
## Duff depth was lower in burned units in 6 of 6 pairs (mean -1.3 cm; 95% CI -2.4 to -0.2).
## Leaf litter and total midstory density were lower on average (90% CI excludes zero; 95% does not)
## All other responses: not detected at 95%; fuel loads and light were too variable among pairs to resolve differences of this size.

## Leave one out check for duff
qa_duff_loo <- unit_contrasts |>
  filter(metric == "duff_depth_cm") |>
  pull(pair) |>
  map_dfr(\(drop_pair) {
    x <- unit_contrasts |>
      filter(metric == "duff_depth_cm", pair != drop_pair) |>
      pull(contrast)
    tibble(dropped = drop_pair, mean = mean(x),
           ci_half = qt(0.975, length(x) - 1) * sd(x) / sqrt(length(x)),
           k_neg = sum(x < 0), n = length(x))
  }) |>
  mutate(ci_low = mean - ci_half, ci_high = mean + ci_half)
qa_duff_loo
# Sign of duff survives a leave one out test, but the 95% confidence interval doesn't. 
# Dropping any one pair leaves the same sign (5 of 5; mean -1.1 to -1.5 cm), but the 95% interval then includes zero when DANS, FINZ, or SHCP1 is removed

## Grid v Transect Cross Check ----
xcheck_metrics <- c("duff_depth_cm", "mid_total_surf", "leaf_litter", "herb_total", "DIFN")

xcheck <- master |>
  filter(site %in% c("DANS", "WARR")) |>
  pivot_longer(all_of(xcheck_metrics), names_to = "metric") |>
  summarise(mean = mean(value, na.rm = TRUE),
            n = sum(!is.na(value)),
            .by = c(design, site, trt, metric)) |>
  pivot_wider(id_cols = c(design, site, metric),
              names_from = trt, values_from = c(mean, n)) |>
  mutate(contrast = mean_B - mean_U) |>
  pivot_wider(id_cols = c(site, metric), names_from = design,
              values_from = c(contrast, n_B, n_U)) |>
  mutate(same_sign = sign(contrast_grid) == sign(contrast_transect))

xcheck
write_csv(xcheck, file.path(out_dir, "grid_transect_crosscheck.csv"))
## Duff depth direction stays the same across designs at both sites
## Total midstory sign and size stays consistent across designs
## Leaf Litter: Dans agrees; WARR flips from -0.13 (transect) to 0.14 (grid)
## Herbaceous cover: flips at both sites (DANS -0.18 vs +0.03, WARR +0.17 vs -0.04)
## DIFN: Flips at Dans (-3.2 vs +2.4)m sign matches at WARR but grid contrast is ~8x larger (8.4 vs 1.0)

## Time & Area QA ----
time_area_qa <- unit_contrasts |>
  filter(!is.na(contrast)) |>
  summarise(
    n_pairs = n(),
    rho_years = cor(contrast, years_since_burn, method = "spearman"),
    rho_area = cor(contrast, burn_area_ha, method = "spearman"),
    .by = metric
  )

time_area_qa
# Confounded with site

# 2. Plot-level models (robustness check) ----
# Replicates: 240 plots are subsamples of 12 units. The 12 units form 6 pairs, and the treatment contrast should be at the pair level
# Unburned is the reference
mod_dat <- master |>
  filter(design == "transect") |>
  mutate(trt = factor(trt, levels = c("U", "B")),
         pair = factor(pair))

m_duff <- glmmTMB(duff_depth_cm ~ trt + (1 | pair) + (1 | pair:trt),
                  data = mod_dat)

m_mid <- glmmTMB(mid_total ~ trt + (1 | pair) + (1 | pair:trt),
                 family = nbinom2, data = mod_dat)

summary(m_duff)
summary(m_mid)

## Check Residuals ----
res_duff <- simulateResiduals(m_duff, n = 1000, seed = 3712)
plot(res_duff)

res_mid <- simulateResiduals(m_mid, n = 1000, seed = 3712)
plot(res_mid)
testZeroInflation(res_mid)

testResiduals(res_duff, plot = FALSE)
testResiduals(res_mid, plot = FALSE)

out_plots <- mod_dat$Plot_ID[res_duff$scaledResiduals %in% c(0, 1)]
out_plots

m_duff_trim <- update(m_duff, data = filter(mod_dat, !Plot_ID %in% out_plots))
fixef(m_duff_trim)$cond["trtB"]

qa_duff_outliers <- mod_dat |>
  filter(Plot_ID %in% out_plots) |>
  select(Plot_ID, duff_depth_cm) |>
  mutate(trtB_full = fixef(m_duff)$cond[["trtB"]],
         trtB_trimmed = fixef(m_duff_trim)$cond[["trtB"]])
qa_duff_outliers

## Spatial Autocorrelation of Residuals within Units ----
## Within a unit, quadrats near each other may have similar residuals even after the treatment and random effects are fitted. That would mean the plots in a unit carry less independent information than the model assumes
## Computing Moran's I on the model residuals seperately for each of the units
## Power is low since units have 12-24 plots. The summary is not a single pooled p, it's the number of units with positive I and the number with p<0.05. Some of these are expected just by chance.
duff_dat <- mod_dat |> 
  filter(!is.na(duff_depth_cm)) |> 
  mutate(resid_duff = resid(m_duff, type = "pearson"))

mid_dat <- mod_dat |>
  filter(!is.na(mid_total)) |>
  mutate(resid_mid = resid(m_mid, type = "pearson"))

moran_by_unit <- function(dat, resid_col) {
  dat |>
    st_as_sf(coords = c("lon_NAD83", "lat_NAD83"), crs = 4269) |>
    st_transform(26917) |>
    group_split(unit) |>
    map_dfr(\(u) {
      d <- as.matrix(dist(st_coordinates(u)))
      w <- 1 / d
      diag(w) <- 0
      w[!is.finite(w)] <- 0
      m <- Moran.I(u[[resid_col]], w)
      tibble(unit = u$unit[1], n = nrow(u), I = m$observed,
             expected = m$expected, p = m$p.value)
    })
}

moran_duff <- moran_by_unit(duff_dat, "resid_duff")
moran_duff

moran_mid <- moran_by_unit(mid_dat, "resid_mid")
moran_mid
## Model residuals show + spatial autocorrelation within some units (4/12 for duff, 5/12 for midstory; Moran's I up to 0.32 and 0.16). Checked but not modelled & unit-level contrast were the primary analysis
# TODO Could check whether a transect-level random affect absorbs the autocorrelation (doubt it would though)

## RF to check variable importance ----
topo_cov <- c("elev", "northness", "eastness", "slope", "beers_aspect", "tpi", "twi")

rf_importance <- function(response, dat) {
  d <- dat |> filter(trt == "U", design == "transect") |>
    select(all_of(c(response, topo_cov))) |> drop_na()
  set.seed(5127)
  m <- randomForest(reformulate(topo_cov, response), data = d,
                    ntree = 1000, importance = TRUE)
  importance(m) |>
    as_tibble(rownames = "covariate") |>
    transmute(covariate, pct_inc_mse = `%IncMSE`, n = nrow(d), var_expl = last(m$rsq)) |>
    arrange(desc(pct_inc_mse))
}

rf_duff <- rf_importance("duff_depth_cm", master)
rf_mid  <- rf_importance("mid_total", master)
rf_duff
rf_mid
## Northness and elevation were top 2 for both
qa_pair_topo <- master |>
  filter(design == "transect") |>
  summarise(across(c(elev, northness), mean), .by = c(pair, trt)) |>
  pivot_wider(names_from = trt, values_from = c(elev, northness)) |>
  mutate(elev_diff_B_minus_U = elev_B - elev_U,
         northness_diff_B_minus_U = northness_B - northness_U)
qa_pair_topo

## Check elevation imbalances
## Covariate sensitivity analysis ----
# Fit same model with 1 standardized covariate added at a time compared with the mdoel without any covariate
# Question is whether B v. U estimate (trtB) and its SE move
covs <- c("elev", "northness", "Base_Sat_Pct")

fit_sens <- function(response, family, dat) {
  dat <- dat |> filter(if_all(all_of(c(response, covs)), \(x) !is.na(x)))
  map_dfr(c("none", covs), \(cv) {
    terms <- c("trt", if (cv != "none") paste0("scale(", cv, ")"),
               "(1 | pair)", "(1 | pair:trt)")
    m <- glmmTMB(reformulate(terms, response), family = family, data = dat)
    tibble(covariate = cv,
           n = nrow(dat),
           est = fixef(m)$cond[["trtB"]],
           se = sqrt(diag(vcov(m)$cond))[["trtB"]])
  })
}

sens_duff <- fit_sens("duff_depth_cm", gaussian(), mod_dat)
sens_mid  <- fit_sens("mid_total", nbinom2, mod_dat)
sens_duff
sens_mid

## Assemble Model Results ----
get_row <- function(m, response, scale_note, phase1_metric) {
  est <- fixef(m)$cond[["trtB"]]
  se <- sqrt(diag(vcov(m)$cond))[["trtB"]]
  tibble(response, scale = scale_note, estimate = est, se = se,
         ci_low = est - qt(0.975, 5) * se,
         ci_high = est + qt(0.975, 5) * se,
         pd_hessian = m$sdr$pdHess, phase1_metric)
}

model_results <- bind_rows(
  get_row(m_duff, "duff_depth_cm", "cm", "duff_depth_cm"),
  get_row(m_mid, "mid_total", "log count ratio", "mid_total_surf")
) |>
  left_join(pair_summary |> select(phase1_metric = metric, phase1_mean = mean_contrast),
            by = "phase1_metric") |>
  mutate(agree_sign = sign(estimate) == sign(phase1_mean))

write_csv(model_results, file.path(out_dir, "model_results.csv"))
model_results

# Sampling Methods Comparison ----
methods_path <- here("04_Deliverables/AGU_2026/forest_sampling_methods_comparison.csv")
effort_levels <- c("None", "Very Low", "Low", "Moderate", "High", "Very High")
effort_cols <- c("field_labor", "office_labor", "instrument_cost")

benchmarks <- c("Ocular Estimate (Fixed Quadrat)", "Photoload Technique",
                "Drone Multispectral & RGB (UAS)", "Airborne / Drone LiDAR (ALS/UAS)",
                "Fixed-Area DBH & Botanical Plot")

methods <- read_csv(methods_path) |>
  rename_with(\(x) str_to_lower(str_replace_all(x, " ", "_"))) |>
  bind_rows(tibble(
    category = "Basal Area, Size & Species",
    sampling_method = "3 m Ground-Taped Midstory Tally",
    field_labor = "Low", office_labor = "Very Low", instrument_cost = "Very Low"
  )) |>
  mutate(
    field_labor = replace_na(field_labor, "None"),
    benchmark = sampling_method %in% benchmarks,
    across(all_of(effort_cols), \(x) factor(x, levels = effort_levels, ordered = TRUE))
  )

stopifnot(
  nrow(methods) == 28,
  sum(methods$benchmark) == 5,
  !anyNA(methods[effort_cols])
)

# Which sampling method produced each response in this study (used for F5 detected / not detected labels)
methods_to_responses <- tribble(
  ~metric, ~sampling_method, ~note,
  "duff_depth_cm", "Point Profile Measurement", NA,
  "fuel_height_cm", "Planar Intercept (Brown's Method)", "3 readings per plane; tallest fuel in each third of the plane",
  "Mg_ha_woody_total", "Planar Intercept (Brown's Method)", NA,
  "Mg_ha_CWD_total", "Planar Intercept (Brown's Method)", NA,
  "leaf_litter", "Photo-Quadrat (Downward)", NA,
  "bare_soil", "Photo-Quadrat (Downward)", NA,
  "herb_total", "Photo-Quadrat (Downward)", NA,
  "invasive", "Photo-Quadrat (Downward)", NA,
  "woody_pyrophytic", "Photo-Quadrat (Downward)", NA,
  "woody_mesic", "Photo-Quadrat (Downward)", NA,
  "DIFN", "Hemispherical Photo (Fisheye)", NA,
  "mid_total_surf", "3 m Ground-Taped Midstory Tally", NA,
  "mid_pyro_surf", "3 m Ground-Taped Midstory Tally", NA,
  "mid_mesic_surf", "3 m Ground-Taped Midstory Tally", NA
) |>
  left_join(pair_summary |> select(metric, wording), by = "metric") |>
  left_join(precision_levels |> distinct(metric, max_ci_level), by = "metric")

stopifnot(all(methods_to_responses$sampling_method %in% methods$sampling_method),
          !anyNA(methods_to_responses$wording))

write_csv(methods, file.path(out_dir, "methods_effort.csv"))
write_csv(methods_to_responses, file.path(out_dir, "methods_to_responses.csv"))

# 3. QA WORKBOOK ----
# One sheet per check; results tables (unit_contrasts, pair_summary, precision_levels, model_results, grid_transect_crosscheck) stay as separate CSVs
# Open items to resolve against the physical field notebooks before the number audit (5.2)
qa_field_checks <- tribble(
  ~plot_or_unit, ~issue, ~affects, ~status,
  "WARR_BG_24", "Grid midstory counts are NA in the master (believed to be recorded by hand)", "Grid cross-check: WARR midstory (29 of 30 burned grid points)", "open",
  "DANS_BG_7", "Missing from the overstory data sheet (BAF 10; midstory count = 6)", "Grid overstory (64 of 65 points); expected tallies not yet known", "open",
  "SHCP_U1, SHCP_B1, SHCP_B2", "10-13 overstory plots per unit, against 3 per block of 12 plots elsewhere", "Overstory n per unit; Limitations wording on the overstory subsample", "open",
  "SHCP_U2", "6 overstory plots in a 12-plot unit (3 expected)", "Overstory n per unit", "open",
  "FINZ_U1", "7 overstory plots in a 24-plot unit (6 expected)", "Overstory n per unit", "open"
)

qa_notes <- tribble(
  ~sheet, ~what_it_shows,
  "na_by_design", "NA counts per metric for transect and grid plots",
  "plots_per_unit", "Plots and overstory-sampled plots per unit (n = 6 pairs is the unit of replication)",
  "zero_fraction", "Fraction of transect plots equal to zero per response",
  "field_notebook_checks", "Open items to confirm against the physical field notebooks (missing grid midstory and overstory entries, overstory plot counts per unit)",
  "excluded_plots", "Plots excluded per metric: FINZ_U1-2-6 (ground-cover photo lost), SHCP_B1-2-2 (photo too blurry, not_identifiable = 1), SHCP_U1-4-2 (midstory tally missing); grid midstory NA is unverified against field notebook",
  "baf30", "WARR overstory basal area with and without the three BAF 30 plots (WARR_U1-3-1 and two grid points)",
  "not_identifiable", "Ground-cover not_identifiable by site and treatment",
  "cov_imbalance", "Burned minus unburned unit means for topographic and soil covariates, by pair (soil values are unit composites)",
  "pair_topo", "Elevation and northness by pair; northness differs most in SHCP1, SHCP2, FINZ",
  "duff_leave_one_out", "Duff contrast across pairs with each pair dropped: sign holds (5 of 5), 95% CI includes zero when DANS, FINZ or SHCP1 is dropped",
  "duff_outliers", "Three plots outside the simulated residual range; trtB estimate with and without them",
  "moran_residuals", "Moran's I of model residuals within units (duff: 4 of 12 units p < 0.05; midstory: 5 of 12); checked, not modelled",
  "rf_importance", "Exploratory random forest on unburned transect plots, topographic predictors only (OOB variance explained about 0.11 to 0.13); used only to choose sensitivity covariates",
  "covariate_sensitivity", "Burned-minus-unburned model estimate with one covariate added at a time",
  "time_area_rho", "Spearman rho of pair contrasts against years since burn and burned area (n = 6; confounded with site; descriptive only)"
)

qa <- list(
  notes = qa_notes,
  na_by_design = qa_na,
  plots_per_unit = qa_units,
  zero_fraction = qa_zero,
  excluded_plots = qa_excluded,
  field_notebook_checks = qa_field_checks,
  baf30 = qa_baf30,
  not_identifiable = qa_not_identifiable,
  cov_imbalance = qa_cov_imbalance,
  pair_topo = qa_pair_topo,
  duff_leave_one_out = qa_duff_loo,
  duff_outliers = qa_duff_outliers,
  moran_residuals = bind_rows(duff = moran_duff, midstory = moran_mid, .id = "response"),
  rf_importance = bind_rows(duff = rf_duff, midstory = rf_mid, .id = "response"),
  covariate_sensitivity = bind_rows(duff = sens_duff, midstory = sens_mid, .id = "response"),
  time_area_rho = time_area_qa
)

stopifnot(all(nchar(names(qa)) <= 31), setequal(qa_notes$sheet, setdiff(names(qa), "notes")))

write_xlsx(qa, file.path(out_dir, "ch1_poster_qa.xlsx"))
