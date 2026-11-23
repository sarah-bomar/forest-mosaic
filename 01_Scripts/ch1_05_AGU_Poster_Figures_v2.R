#' @title AGU Poster Figures (v2)
#' @description Paired burned/unburned contrasts at the unit-pair level.
#' Replicate shown = transect mean (quadrats are averaged first).
#' Transect-design points only; grid points (BG/UG) are intentionally excluded.
#' All contrasts are observational (Burned minus Unburned); no pre-fire data.

# 0. SETUP ----
library(tidyverse)
library(here)

set.seed(3817)

out_dir <- here("04_Deliverables/AGU_2026/figures_v2")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

# Prism basal area factor: BAF 10 ft2/ac -> m2/ha per tallied tree (VERIFY against field protocol)
BAF_M2HA <- 10 * 0.092903 / 0.404686
# Midstory plot radius (m)
MID_RADIUS_M <- 3

trt_cols <- c(Burned = "#D47A34", Unburned = "#52606D")
poster_cols <- c("#D47A34", "#4A3D01", "#52606D", "#E8CF79")
tint <- function(col, f) colorRampPalette(c(col, "white"))(101)[round(f * 100) + 1]
site_cols <- c(
  DANS = poster_cols[1], FINZ = poster_cols[2], FTHI = poster_cols[3],
  SHCP1 = poster_cols[4], SHCP2 = tint(poster_cols[1], 0.55), WARR = tint(poster_cols[3], 0.55)
)

theme_poster <- function(base_size = 22) {
  theme_minimal(base_size = base_size) +
    theme(
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold"),
      legend.position = "bottom",
      plot.margin = margin(8, 12, 8, 8)
    )
}

# 1. DATA PREP ----
transect_pat <- "^[A-Z]+_[BU]\\d-\\d+-\\d+$"
mean_na <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)

q <- read_csv(here("02_Data/processed/ch1_vars_master.csv"), show_col_types = FALSE) |>
  mutate(
    unit = substr(Plot_ID, 6, 7),
    # SHCP is two sites, one burned/unburned pair each
    site = case_when(
      str_starts(Plot_ID, "SHCP") & unit %in% c("B1", "U1") ~ "SHCP1",
      str_starts(Plot_ID, "SHCP") & unit %in% c("B2", "U2") ~ "SHCP2",
      TRUE ~ substr(Plot_ID, 1, 4)
    ),
    treatment = if_else(str_starts(unit, "B"), "Burned", "Unburned"),
    design = if_else(str_detect(Plot_ID, transect_pat), "transect", "grid"),
    transect = str_extract(Plot_ID, "(?<=-)\\d+(?=-\\d+$)")
  ) |>
  filter(design == "transect") |>
  mutate(
    # Cover guilds, summed per quadrat first (proportion -> %)
    herb_pct         = 100 * (native_forbs + native_grasses + ferns),
    woody_pyro_pct   = 100 * woody_pyrophytic,
    woody_mesic_pct  = 100 * woody_mesic,
    woody_conif_pct  = 100 * woody_conifer,
    invasive_pct     = 100 * invasive,
    bare_soil_pct    = 100 * bare_soil,
    leaf_litter_pct  = 100 * leaf_litter,
    moss_lichen_pct  = 100 * moss_lichen,
    other_pct        = 100 * (rock + live_tree + not_identifiable),
    # Stem data exist for only a subset of quadrats, but the master file fills *_total with 0
    # where components are NA. Recompute totals so unmeasured quadrats stay NA.
    mid_total  = if_else(if_all(c(mid_pyro, mid_mesic, mid_conifer), is.na), NA_real_,
                         rowSums(pick(mid_pyro, mid_mesic, mid_conifer), na.rm = TRUE)),
    over_total = if_else(if_all(c(over_pyro, over_mesic, over_conifer), is.na), NA_real_,
                         rowSums(pick(over_pyro, over_mesic, over_conifer), na.rm = TRUE))
  )

# Transect means (the displayed replicate)
transect_df <- q |>
  group_by(site, treatment, unit, transect) |>
  summarise(
    n_quad = n(),
    n_over_quad = sum(!is.na(over_total)),
    across(
      c(duff_depth_cm, fuel_height_cm, Mg_ha_FWD_total, Mg_ha_CWD_total, DIFN,
        herb_pct:other_pct,
        mid_pyro, mid_mesic, mid_conifer, mid_total,
        over_pyro, over_mesic, over_conifer, over_total,
        elev, slope, beers_aspect, twi),
      mean_na
    ),
    .groups = "drop"
  ) |>
  mutate(
    mid_stems_ha     = mid_total * 10000 / (pi * MID_RADIUS_M^2),
    over_ba_m2ha     = over_total * BAF_M2HA,
    mid_mesic_share  = if_else(mid_total > 0, 100 * mid_mesic / mid_total, NA_real_),
    over_mesic_share = if_else(over_total > 0, 100 * over_mesic / over_total, NA_real_),
    rep_id = paste(unit, transect, sep = "-")
  )

# Soil: one value per Soil_ID (soil values are copied across plots), so replicate = Soil_ID
soil_rep <- q |>
  distinct(site, treatment, unit, Soil_ID, Base_Sat_Pct, pH) |>
  drop_na(Base_Sat_Pct) |>
  pivot_longer(c(Base_Sat_Pct, pH), names_to = "var", values_to = "value") |>
  rename(rep_id = Soil_ID)

# Response specification: label, domain, display transform
spec <- tribble(
  ~var,               ~label,                          ~domain,         ~trans,
  "duff_depth_cm",    "Duff depth (cm)",               "Fuels",         "identity",
  "fuel_height_cm",   "Fuel-bed height (cm)",          "Fuels",         "identity",
  "Mg_ha_FWD_total",  "FWD (Mg/ha)",                   "Fuels",         "identity",
  "Mg_ha_CWD_total",  "CWD (log1p Mg/ha)",             "Fuels",         "log1p",
  "DIFN",             "Canopy openness (DIFN)",        "Light",         "identity",
  "bare_soil_pct",    "Bare soil (%)",                 "Ground cover",  "identity",
  "leaf_litter_pct",  "Leaf litter (%)",               "Ground cover",  "identity",
  "herb_pct",         "Herbaceous + fern (%)",         "Ground cover",  "identity",
  "woody_pyro_pct",   "Woody pyrophytic (%)",          "Ground cover",  "identity",
  "woody_mesic_pct",  "Woody mesic (%)",               "Ground cover",  "identity",
  "invasive_pct",     "Invasive (%)",                  "Ground cover",  "identity",
  "mid_stems_ha",     "Midstory stems (per ha)",       "Stand",         "identity",
  "mid_mesic_share",  "Midstory mesic share (%)",      "Stand",         "identity",
  "over_ba_m2ha",     "Overstory basal area (m2/ha)",  "Stand",         "identity",
  "over_mesic_share", "Overstory mesic share (%)",     "Stand",         "identity",
  "elev",             "Elevation (m)",                 "Context",       "identity",
  "slope",            "Slope (deg)",                   "Context",       "identity",
  "beers_aspect",     "Beers aspect (0 = SW, 2 = NE)", "Context",       "identity",
  "twi",              "TWI",                           "Context",       "identity",
  "Base_Sat_Pct",     "Base saturation (%)",           "Context",       "identity",
  "pH",               "Soil pH",                       "Context",       "identity"
)

rep_long <- transect_df |>
  select(site, treatment, unit, rep_id, all_of(setdiff(spec$var, c("Base_Sat_Pct", "pH")))) |>
  pivot_longer(-c(site, treatment, unit, rep_id), names_to = "var", values_to = "value") |>
  bind_rows(soil_rep) |>
  left_join(spec, by = "var") |>
  mutate(value_plot = if_else(trans == "log1p", log1p(pmax(value, 0)), value))

# Site order for display: mean elevation (an exploratory ordering, not an inference)
site_order <- transect_df |>
  group_by(site) |>
  summarise(elev = mean(elev, na.rm = TRUE)) |>
  arrange(elev) |>
  pull(site)

# Pair-level contrasts (Burned - Unburned); one pair per site
pair_df <- rep_long |>
  filter(!is.na(value_plot)) |>
  group_by(site, var, label, domain, treatment) |>
  summarise(m = mean(value_plot), m_raw = mean(value), n_rep = n(), .groups = "drop") |>
  pivot_wider(names_from = treatment, values_from = c(m, m_raw, n_rep)) |>
  left_join(
    rep_long |>
      filter(!is.na(value_plot)) |>
      group_by(var) |>
      summarise(sd_all = sd(value_plot), .groups = "drop"),
    by = "var"
  ) |>
  mutate(
    diff = m_Burned - m_Unburned,
    diff_raw = m_raw_Burned - m_raw_Unburned,
    diff_z = diff / sd_all
  )

# Checks
print(transect_df |> group_by(site, unit) |>
        summarise(n_transects = n(), overstory_quads_per_transect = paste(n_over_quad, collapse = "/"), .groups = "drop"))
print(transect_df |> summarise(across(everything(), ~ sum(is.na(.x)))) |> select(where(~ .x > 0)))
stopifnot(all(abs(rowSums(q[c("herb_pct", "woody_pyro_pct", "woody_mesic_pct", "woody_conif_pct",
                              "invasive_pct", "bare_soil_pct", "leaf_litter_pct", "moss_lichen_pct",
                              "other_pct")]) - 100) < 1e-6, na.rm = TRUE))

save_fig <- function(plot, name, w, h) {
  ggsave(file.path(out_dir, paste0(name, ".png")), plot, width = w, height = h, dpi = 300, bg = "white")
  plot
}

# 2. F1: EFFECT MATRIX ----
# Fill = difference scaled by the SD of transect means for that response (all sites);
# cell label = raw Burned - Unburned difference.
matrix_df <- pair_df |>
  filter(domain != "Context") |>
  mutate(
    site = factor(site, levels = site_order),
    label = factor(label, levels = rev(spec$label)),
    domain = factor(domain, levels = c("Fuels", "Light", "Ground cover", "Stand"))
  )

f1_matrix <- ggplot(matrix_df, aes(site, label, fill = diff_z)) +
  geom_tile(color = "white", linewidth = 0.8) +
  geom_text(aes(label = signif(diff_raw, 2)), size = 6) +
  facet_grid(domain ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_x_discrete(position = "top") +
  scale_fill_gradient2(
    low = trt_cols[["Unburned"]], mid = "white", high = trt_cols[["Burned"]],
    limits = c(-2, 2), oob = scales::squish, na.value = "grey85",
    name = "Burned - Unburned\n(SD units)"
  ) +
  labs(x = NULL, y = NULL) +
  theme_poster() +
  theme(
    panel.grid = element_blank(),
    strip.placement = "outside",
    strip.text.y.left = element_text(angle = 0),
    legend.key.width = unit(1.2, "in")
  )

# 3. PAIRED DUMBBELL HELPER ----
plot_dumbbell <- function(vars, nrow = 1) {
  lab_levels <- spec$label[match(vars, spec$var)]
  reps <- rep_long |>
    filter(var %in% vars, !is.na(value_plot)) |>
    mutate(site = factor(site, levels = rev(site_order)),
           label = factor(label, levels = lab_levels))
  seg <- reps |>
    group_by(site, label, treatment) |>
    summarise(m = mean(value_plot), .groups = "drop") |>
    pivot_wider(names_from = treatment, values_from = m)

  ggplot() +
    geom_segment(data = seg, aes(x = Unburned, xend = Burned, y = site, yend = site),
                 color = "grey55", linewidth = 1.2) +
    geom_point(data = reps, aes(value_plot, site, color = treatment),
               position = position_jitter(height = 0.14, width = 0, seed = 3817),
               size = 2.6, alpha = 0.45) +
    geom_point(data = pivot_longer(seg, c(Burned, Unburned), names_to = "treatment", values_to = "m"),
               aes(m, site, color = treatment), size = 6.5) +
    facet_wrap(~label, scales = "free_x", nrow = nrow) +
    scale_color_manual(values = trt_cols, name = NULL) +
    labs(x = NULL, y = NULL) +
    theme_poster()
}

# 4. F2-F6 ----
f2_fuel     <- plot_dumbbell(c("duff_depth_cm", "Mg_ha_FWD_total", "Mg_ha_CWD_total", "fuel_height_cm"))
f3_regen    <- plot_dumbbell(c("DIFN", "mid_mesic_share", "woody_pyro_pct", "woody_mesic_pct"))
f5_stand    <- plot_dumbbell(c("mid_stems_ha", "over_ba_m2ha", "over_mesic_share"))
f6_context  <- plot_dumbbell(c("elev", "slope", "beers_aspect", "twi", "Base_Sat_Pct", "pH"), nrow = 2)

# F4: ground-cover guild differences (percentage points), one dot per pair
guild_vars <- c("herb_pct", "woody_pyro_pct", "woody_mesic_pct", "bare_soil_pct",
                "leaf_litter_pct", "invasive_pct")
f4_df <- pair_df |>
  filter(var %in% guild_vars) |>
  mutate(label = fct_reorder(label, diff, .fun = median))

f4_ground <- ggplot(f4_df, aes(diff, label, fill = site)) +
  geom_vline(xintercept = 0, color = "grey30") +
  geom_point(shape = 21, size = 6, color = "black", stroke = 0.6) +
  scale_fill_manual(values = site_cols, breaks = site_order, name = NULL) +
  labs(x = "Burned - Unburned (percentage points of cover)", y = NULL) +
  theme_poster()

# 5. EXPORT (inches = final poster size) ----
save_fig(f1_matrix,  "F1_effect_matrix", 20, 14)
save_fig(f2_fuel,    "F2_fuel_bed",      20, 7)
save_fig(f3_regen,   "F3_regen_light",   20, 7)
save_fig(f4_ground,  "F4_ground_cover",  12, 8)
save_fig(f5_stand,   "F5_stand",         16, 7)
save_fig(f6_context, "F6_context",       16, 10)
