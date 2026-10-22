library(readr)
library(dplyr)
library(here)

build_dem_sphere <- function() {
  dem_path <- here("02_Data/processed/ch1_dem_derived_metrics.csv")

  if (!file.exists(dem_path)) {
    stop("DEM-derived metrics CSV not found at: ", dem_path)
  }

  dem <- read_csv(dem_path, show_col_types = FALSE) |>
    transmute(
      Plot_ID,
      elevation,
      slope_deg,
      trasp,
      tpi,
      twi
    ) |>
    distinct(Plot_ID, .keep_all = TRUE)

  write_csv(dem, here("02_Data/processed/ch1_dem_sphere.csv"), na = "")
  invisible(dem)
}

build_dem_sphere()
