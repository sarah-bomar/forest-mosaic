#' @title CHAPTER 1 ANALYSIS
#' @description This script follows a somewhat classical analysis workflow for the dissertation data. It includes 
#' @author Sarah Bomar
#' @date 2026-10-27

# 0. SETUP AND CONFIGURATION ----
library(tidyverse)
library(vegan)
library(MASS)
library(betareg)
library(lme4)
library(car)
library(corrplot)
library(caret)

master_data_path <- "02_Data/processed/ch1_vars_master.csv"

# 1. PREPARE DATA ----
df <- read_csv(master_data_path) |> 
  mutate(
    SiteCode = as.factor(str_extract(Plot_ID, "[A-Z]_")),
    Treatment = factor(case_when(
      str_detect(Plot_ID, "_B") ~ "Burned",
      str_detect(Plot_ID, "_U") ~ "Control",
    ), levels = c("Burned", "Control"))
    )

# 2. VARIABLE TRIMMING ----
## 2. NMDS
nmds_matrix <- df |> 
  dplyr::select(native_forbs, native_grasses, ferns, woody_mesic, woody_pyrophytic, woody_conifer, invasive, bare_soil, leaf_litter, moss_lichen, rock, live_tree) |> 
  na.omit()

nmds_out <- metaMDS(nmds_matrix, distance = "bray", k = 2, trymax = 100)

# Plot NMDS space colored by Treatment
plot(nmds_out, type = "n", main = "Ground Cover NMDS by Treatment")
points(nmds_out, display = "sites", col = as.numeric(df$Treatment), pch = 16)
legend("topleft", legend = levels(df$Treatment), col = 1:2, pch = 16)
