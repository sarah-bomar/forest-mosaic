library(readr)
library(dplyr)
library(here)

sphere_files <- c(
  "ch1_fuel_sphere.csv",
  "ch1_ground_cover_sphere.csv",
  "ch1_dem_sphere.csv",
  "ch1_midstory_sphere.csv",
  "ch1_overstory_sphere.csv",
  "ch1_canopy_sphere.csv"
)

sphere_dir <- here("02_Data/processed")

load_sphere <- function(file_name) {
  read_csv(file.path(sphere_dir, file_name), show_col_types = FALSE)
}

master <- load_sphere(sphere_files[1]) |>
  left_join(
    load_sphere(sphere_files[2]),
    by = c("Plot_ID", "Site", "Subsite", "Transect", "Quadrat")
  ) |>
  left_join(load_sphere(sphere_files[3]), by = "Plot_ID") |>
  left_join(
    load_sphere(sphere_files[4]),
    by = c("Plot_ID", "Site", "Subsite", "Transect", "Quadrat")
  ) |>
  left_join(
    load_sphere(sphere_files[5]),
    by = c("Plot_ID", "Site", "Subsite", "Transect", "Quadrat")
  ) |>
  left_join(load_sphere(sphere_files[6]), by = "Plot_ID")

final_order <- c(
  "Plot_ID",
  "Site",
  "Subsite",
  "Transect",
  "Quadrat",
  "elevation",
  "slope_deg",
  "trasp",
  "tpi",
  "twi",
  "field_slope",
  "bare_soil",
  "leaf_litter",
  "native_forbs",
  "woody_mesic",
  "woody_pyrophytic",
  "native_grasses",
  "invasive",
  "moss_lichen",
  "ferns",
  "live_tree",
  "woody_conifer",
  "rock",
  "not_identifiable",
  "mid_pyro",
  "mid_mesic",
  "mid_conifer",
  "over_pyro",
  "over_mesic",
  "over_conifer",
  "Mg_ha_1hr",
  "Mg_ha_10hr",
  "Mg_ha_100hr",
  "Mg_ha_FWD_total",
  "Mg_ha_CWD_total",
  "Mg_ha_woody_total",
  "duff_depth_cm",
  "fuel_height_cm",
  "Le",
  "L",
  "LX",
  "LXG1",
  "LXG2",
  "DIFN",
  "MTA.ell",
  "x",
  "thd"
)

master <- master |>
  select(all_of(final_order))

write_csv(master, here("02_Data/processed/ch1_master_processed.csv"), na = "")
message("Wrote master dataset to ", here("02_Data/processed/ch1_master_processed.csv"))
