#' @title DEM 10m point extraction
#' @description Derive slope, transformed aspect, tpi, twi, topo_class (ridge, slope, valley), and asp_class (warm/cool) for all field sampling points
#' @author Sarah Bomar

# 0. Setup and Config ----
library(terra)
library(tidyverse)
library(here)

dem_path <- here("02_Data/raw/MU_10m_DEM/")
output_path <- here("02_Data/processed/ch1_dem_sphere.csv")

# 1. Load DEM rasters ----
# write a function to load and join all raster files located in the dem_path folde

dem_import <- function(dem_path) {}
