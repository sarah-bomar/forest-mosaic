library(readr)
library(dplyr)
library(here)

build_midstory_sphere <- function() {
  midstory <- read_csv(
    here("02_Data/raw/ch1_2026_field_collection.csv"),
    show_col_types = FALSE
  ) |>
    transmute(
      Plot_ID,
      Site,
      Subsite,
      Transect,
      Quadrat,
      mid_pyro,
      mid_mesic,
      mid_conifer,
      mid_total = rowSums(
        across(c(mid_pyro, mid_mesic, mid_conifer), as.numeric),
        na.rm = TRUE
      )
    )

  write_csv(
    midstory,
    here("02_Data/processed/ch1_midstory_sphere.csv"),
    na = ""
  )
  invisible(midstory)
}

build_midstory_sphere()
