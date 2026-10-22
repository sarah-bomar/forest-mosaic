library(readr)
library(dplyr)
library(tidyr)
library(stringr)
library(here)

build_canopy_sphere <- function() {
  canopy_path <- here(
    "02_Data/processed/ch1_canopy_images/analysis_canopy/canopy_metrics_location_summary.csv"
  )
  if (!file.exists(canopy_path)) {
    stop("Canopy analysis output not found at: ", canopy_path)
  }

  canopy <- read_csv(canopy_path, show_col_types = FALSE) |>
    transmute(
      Plot_ID = str_remove(location_id, "^Summer2026_") |>
        str_remove("_Canopy$"),
      Le,
      L,
      LX,
      LXG1,
      LXG2,
      DIFN,
      MTA.ell,
      x,
      thd
    )

  write_csv(canopy, here("02_Data/processed/ch1_canopy_sphere.csv"), na = "")
  invisible(canopy)
}

build_canopy_sphere()
