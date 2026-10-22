library(readr)
library(dplyr)
library(stringr)
library(here)

source(here("01_Scripts/ch1_01_fuel_loading_calculations.R"))

build_fuel_sphere <- function() {
  raw_field <- read_csv(
    here("02_Data/raw/ch1_2026_field_collection.csv"),
    show_col_types = FALSE
  )

  fuel <- calculate_fuel_loading(
    input_path = here("02_Data/raw/ch1_2026_field_collection.csv"),
    output_path = NULL,
    cwd_length_m = 10.0,
    fwd_length_m = 3.0
  )

  fuel_out <- fuel |>
    transmute(
      Plot_ID,
      Site,
      Subsite,
      Transect,
      Quadrat,
      field_slope = Slope,
      Mg_ha_1hr,
      Mg_ha_10hr,
      Mg_ha_100hr,
      Mg_ha_FWD_total,
      Mg_ha_CWD_total,
      Mg_ha_woody_total,
      duff_depth_cm,
      fuel_height_cm
    )

  write_csv(fuel_out, here("02_Data/processed/ch1_fuel_sphere.csv"), na = "")
  invisible(fuel_out)
}

build_fuel_sphere()
