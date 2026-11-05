#' @title Ch1 Anomaly Space Plots (z-scores)
#' @description Normalizes on three scales: grand mean across all plots (for outlier site detection), regional mean , and control/burn mean (for burn impact identification)

# 0. SETUP AND CONFIGURATION ----
library(tidyverse)
library(here)

master_df <- read_csv(here("02_Data/processed/ch1_vars_master.csv"))
# convert OM_pct to numeric (make "12+" into 12)
master_df$OM_pct <- as.numeric(gsub("\\+", "", master_df$OM_pct))

# 1. DEFINE VARIABLE AND PLOT_ID GROUPS ----
topo_vars <- c("elev", "slope", "aspect", "northness", "eastness", "beers_aspect", "tpi", "twi")
ground_vars <- c("native_forbs", "native_grasses", "ferns", "woody_mesic", "woody_pyrophytic", "woody_conifer", "invasive", "bare_soil", "live_tree", "moss_lichen", "leaf_litter", "rock", "not_identifiable")
tree_vars <- c("mid_pyro", "mid_mesic", "mid_conifer", "mid_total", "over_pyro", "over_mesic","over_conifer", "over_total")
fuel_vars <- c("Mg_ha_1hr", "Mg_ha_10hr", "Mg_ha_100hr", "Mg_ha_FWD_total", "Mg_ha_CWD_sound", "Mg_ha_CWD_rotten", "Mg_ha_CWD_total", "Mg_ha_woody_total", "duff_depth_cm", "fuel_height_cm")
canopy_vars <- c("Le", "L", "LX", "LXG1", "LXG2", "DIFN", "MTA.ell", "x")
soil_vars <- c("pH" , "P_Index", "K_Index", "Mg_Index", "Ca_Index","B_kg_ha", "Mn_kg_ha", "Zn_kg_ha", "SO4-S_kg_ha", "OM_pct", "Buffer_pH",   "P_sat_Pct",    "CEC_meq_100g",  "Base_Sat_Pct")

# 1. DIFFERENCE FROM MEANS ----
# calculate the mean of all of the variables across all plots (grand mean)
grand_means <- master_df %>%
  summarize(across(all_of(c(topo_vars, ground_vars, tree_vars, fuel_vars, canopy_vars, soil_vars)), mean, na.rm = TRUE)) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "grand_mean")

# Plot all variables in anomaly space to identify outliers (plots that are far from the grand mean) in the original scale (not z-scores), separated by site, treatment unit (B1, B2, U1, U2), tpi class, and aspect class (in seperate iterations of variable plots as makes sense)
