#' @title Ch1 Anomaly Space Plots (z-scores)
#' @description Normalizes on three scales: grand mean across all plots (for outlier site detection), regional mean , and control/burn mean (for burn impact identification)

# 0. SETUP AND CONFIGURATION ----
library(tidyverse)

master_df <- read_csv(here("02_Data/processed/ch1_vars_master.csv"))

# 1. Z-SCORE CALCULATION ----
