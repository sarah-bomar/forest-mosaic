# 0. SETUP ----

library(dplyr)
library(stringr)
library(here)

default_baf <- 10
imp_to_metric <- 0.2295684
mid_radius_m <- 3
mid_plot_area_m2 <- pi * mid_radius_m

midstory_overstory <- read.csv(here("02_Data/raw/ch1_2026_field_collection.csv")) |>
  mutate(
    # Detect plots where a 30 BAF prism was recorded in the field notes
    baf_imperial = if_else(
      str_detect(coalesce(Note, ""), regex("30\\s*(baf|prism)", ignore_case = TRUE)),
      30,
      default_baf
    ),

    # Slope correction factor for prism plots: sec(theta) = 1 / cos(slope in radians)
    slope_corr = 1 / cos(as.numeric(Slope) * pi / 100),

    # multipliers to get to per ha metrics
    ba_multiplier = baf_imperial * imp_to_metric * slope_corr,
    mid_multiplier = 10000 / mid_plot_area_m2,

    across(
      c(mid_pyro, mid_mesic, mid_conifer,
        over_pyro, over_mesic, over_conifer, over_invasive),
      as.numeric
    ),

    # 1. Midstory raw counts and stems/ha ----
    # Require all 3 midstory classes to be non-NA to filter out partial rows
    mid_total = if_else(
      if_any(c(mid_pyro, mid_mesic, mid_conifer,), is.na),
      NA_real_,
      mid_pyro + mid_mesic + mid_conifer
    ),
    mid_ha_pyro = mid_pyro * mid_multiplier,
    mid_ha_mesic = mid_mesic * mid_multiplier,
    mid_ha_conifer = mid_conifer * mid_multiplier,
    mid_ha_total = mid_total * mid_multiplier,

    # 2. Overstory slope-corrected metric basal area (m^2/ha) ----
    # Keep NA if all overstory columns are NA; partial NAs = 0
    over_sampled     = !if_all(c(over_pyro, over_mesic, over_conifer), is.na),
    over_ba_pyro     = if_else(over_sampled, coalesce(over_pyro, 0) * ba_multiplier, NA_real_),
    over_ba_mesic    = if_else(over_sampled, coalesce(over_mesic, 0) * ba_multiplier, NA_real_),
    over_ba_conifer  = if_else(over_sampled, coalesce(over_conifer, 0) * ba_multiplier, NA_real_),
    over_ba_invasive = if_else(over_sampled, coalesce(over_invasive, 0) * ba_multiplier, NA_real_),
    over_ba_total    = if_else(
      over_sampled,
      (coalesce(over_pyro, 0) + coalesce(over_mesic, 0) +
         coalesce(over_conifer, 0) + coalesce(over_invasive, 0)) * ba_multiplier,
      NA_real_
    ),

    # 3. Proportions (0-1) used for percentages and hill numbers ----
    p_over_pyro     = if_else(over_ba_total > 0, over_ba_pyro / over_ba_total, NA_real_),
    p_over_mesic    = if_else(over_ba_total > 0, over_ba_mesic / over_ba_total, NA_real_),
    p_over_conifer  = if_else(over_ba_total > 0, over_ba_conifer / over_ba_total, NA_real_),
    p_over_invasive = if_else(over_ba_total > 0, over_ba_invasive / over_ba_total, NA_real_),

    p_mid_pyro      = if_else(mid_total > 0, mid_pyro / mid_total, NA_real_),
    p_mid_mesic     = if_else(mid_total > 0, mid_mesic / mid_total, NA_real_),
    p_mid_conifer   = if_else(mid_total > 0, mid_conifer / mid_total, NA_real_),

    # 4. Relative functional-group shares (% of stratum total) ----
    over_pyro_pct     = p_over_pyro * 100,
    over_mesic_pct    = p_over_mesic * 100,
    over_conifer_pct  = p_over_conifer * 100,
    over_invasive_pct = p_over_invasive * 100,

    mid_pyro_pct      = p_mid_pyro * 100,
    mid_mesic_pct     = p_mid_mesic * 100,
    mid_conifer_pct   = p_mid_conifer * 100,

    # 5. Canopy Recruitment Evaluation ----
    over_pyro_index   = if_else(over_ba_total > 0, (over_ba_pyro - over_ba_mesic) / over_ba_total, NA_real_),
    mid_pyro_index    = if_else(mid_total > 0, (mid_pyro - mid_mesic) / mid_total, NA_real_),
    recruit_gap_pyro  = over_pyro_pct - mid_pyro_pct,

    # 6. Functional Hill Numbers ----
    # q=0 richness, q=1 exp-Shannon, q=2 inverse Simpson
    over_hill_q0 = if_else(
      over_sampled,
      as.numeric(over_ba_pyro > 0) + as.numeric(over_ba_mesic > 0) +
        as.numeric(over_ba_conifer > 0) + as.numeric(over_ba_invasive > 0),
      NA_real_
    ),
    over_hill_q1 = if_else(
      over_ba_total > 0,
      exp(-(
        if_else(p_over_pyro > 0, p_over_pyro * log(p_over_pyro), 0) +
        if_else(p_over_mesic > 0, p_over_mesic * log(p_over_mesic), 0) +
        if_else(p_over_conifer > 0, p_over_conifer * log(p_over_conifer), 0) +
        if_else(p_over_invasive > 0, p_over_invasive * log(p_over_invasive), 0)
      )),
      NA_real_
    ),
    over_hill_q2 = if_else(
      over_ba_total > 0,
      1 / (p_over_pyro^2 + p_over_mesic^2 + p_over_conifer^2 + p_over_invasive^2),
      NA_real_
    ),

    mid_hill_q0 = if_else(
      !is.na(mid_total),
      as.numeric(mid_pyro > 0) + as.numeric(mid_mesic > 0) + as.numeric(mid_conifer > 0),
      NA_real_
    ),
    mid_hill_q1 = if_else(
      mid_total > 0,
      exp(-(
        if_else(p_mid_pyro > 0, p_mid_pyro * log(p_mid_pyro), 0) +
        if_else(p_mid_mesic > 0, p_mid_mesic * log(p_mid_mesic), 0) +
        if_else(p_mid_conifer > 0, p_mid_conifer * log(p_mid_conifer), 0)
      )),
      NA_real_
    ),
    mid_hill_q2 = if_else(
      mid_total > 0,
      1 / (p_mid_pyro^2 + p_mid_mesic^2 + p_mid_conifer^2),
      NA_real_
    )
  ) |>
  select(
    Plot_ID,
    baf_imperial,
    slope_corr,
    mid_pyro, mid_mesic, mid_conifer, mid_total,
    mid_ha_pyro, mid_ha_mesic, mid_ha_conifer, mid_ha_total,
    over_ba_pyro, over_ba_mesic, over_ba_conifer, over_ba_invasive, over_ba_total,
    over_pyro_pct, over_mesic_pct, over_conifer_pct, over_invasive_pct,
    mid_pyro_pct, mid_mesic_pct, mid_conifer_pct,
    over_pyro_index, mid_pyro_index, recruit_gap_pyro,
    over_hill_q0, over_hill_q1, over_hill_q2,
    mid_hill_q0, mid_hill_q1, mid_hill_q2
  )

write.csv(
  midstory_overstory,
  here("02_Data/processed/ch1_vars_midstory_overstory.csv"),
  na = "",
  row.names = FALSE
)