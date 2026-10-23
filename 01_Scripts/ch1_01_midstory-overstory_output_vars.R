library(dplyr)
library(here)

midstory_overstory <- read.csv(here("02_Data/raw/ch1_2026_field_collection.csv")) |>
  transmute(
    Plot_ID,
    mid_pyro,
    mid_mesic,
    mid_conifer,
    mid_total = rowSums(
      across(c(mid_pyro, mid_mesic, mid_conifer), as.numeric),
      na.rm = TRUE
    ),
    over_pyro,
    over_mesic,
    over_conifer,
    over_total = rowSums(
      across(c(over_pyro, over_mesic, over_conifer), as.numeric),
      na.rm = TRUE
    )
  )


write.csv(
  midstory_overstory,
  here("02_Data/processed/ch1_vars_midstory_overstory.csv"),
  na = "", row.names = FALSE
)