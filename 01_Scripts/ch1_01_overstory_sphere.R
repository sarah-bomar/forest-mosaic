library(readr)
library(dplyr)
library(here)

build_overstory_sphere <- function() {
  overstory <- read_csv(
    here("02_Data/raw/ch1_2026_field_collection.csv"),
    show_col_types = FALSE
  ) |>
    transmute(
      Plot_ID,
      Site,
      Subsite,
      Transect,
      Quadrat,
      over_pyro,
      over_mesic,
      over_conifer,
      over_total = rowSums(
        across(c(over_pyro, over_mesic, over_conifer), as.numeric),
        na.rm = TRUE
      )
    )

  write_csv(
    overstory,
    here("02_Data/processed/ch1_overstory_sphere.csv"),
    na = ""
  )
  invisible(overstory)
}

build_overstory_sphere()
