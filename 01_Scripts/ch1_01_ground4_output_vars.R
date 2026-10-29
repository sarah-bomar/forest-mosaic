library(readr)
library(tidyr)
library(dplyr)
library(purrr)
library(stringr)
library(fs)
library(here)

build_ground_cover_output_vars <- function() {
  field_key <- read_csv(
    here("02_Data/raw/ch1_2026_field_collection.csv"),
    show_col_types = FALSE
  ) |>
    transmute(
      Plot_ID,
      Site,
      Subsite,
      Transect,
      Quadrat
    ) |>
    distinct()

  quadrat_files <- dir_ls(
    here("02_Data/processed/ch1_quadrat_data"),
    glob = "*.csv"
  )

  process_quadrat_file <- function(path) {
    fname <- basename(path)
    plot_id <- fname |>
      str_remove("^Summer2026_") |>
      str_remove("_Ground_warped_data\\.csv$")

    read_csv(path, show_col_types = FALSE) |>
      transmute(
        Plot_ID = plot_id,
        classification = str_squish(classification)
      ) |>
      count(Plot_ID, classification, name = "n") |>
      group_by(Plot_ID) |>
      mutate(percent_cover = 100 * n / sum(n)) |>
      ungroup() |>
      select(-n) |>
      pivot_wider(
        names_from = classification,
        values_from = percent_cover,
        values_fill = 0
      )
  }

  raw_cover <- map_dfr(quadrat_files, process_quadrat_file) |>
    left_join(field_key, by = "Plot_ID") |>
    relocate(Plot_ID, Site, Subsite, Transect, Quadrat)

  bare_soil <- if ("Bare Soil" %in% names(raw_cover)) as.numeric(raw_cover[["Bare Soil"]]) else 0
  leaf_litter <- if ("Leaf Litter" %in% names(raw_cover)) as.numeric(raw_cover[["Leaf Litter"]]) else 0
  native_forbs <- if ("Native Forbs" %in% names(raw_cover)) as.numeric(raw_cover[["Native Forbs"]]) else 0
  woody_mesic <- if ("Woody Mesic" %in% names(raw_cover)) as.numeric(raw_cover[["Woody Mesic"]]) else 0
  woody_pyrophytic <- if ("Woody Pyrophytic" %in% names(raw_cover)) as.numeric(raw_cover[["Woody Pyrophytic"]]) else 0
  native_grasses <- if ("Native Grasses" %in% names(raw_cover)) as.numeric(raw_cover[["Native Grasses"]]) else 0
  invasive <- if ("Invasive" %in% names(raw_cover)) as.numeric(raw_cover[["Invasive"]]) else 0
  moss_lichen <- if ("Moss and Lichen" %in% names(raw_cover)) as.numeric(raw_cover[["Moss and Lichen"]]) else 0
  ferns <- if ("Ferns" %in% names(raw_cover)) as.numeric(raw_cover[["Ferns"]]) else 0
  live_tree <- if ("Live Tree" %in% names(raw_cover)) as.numeric(raw_cover[["Live Tree"]]) else 0
  woody_conifer <- if ("Woody Conifer" %in% names(raw_cover)) as.numeric(raw_cover[["Woody Conifer"]]) else 0
  woody_conifer <- woody_conifer + if ("Woody Coniferous" %in% names(raw_cover)) as.numeric(raw_cover[["Woody Coniferous"]]) else 0
  rock <- if ("Rock" %in% names(raw_cover)) as.numeric(raw_cover[["Rock"]]) else 0
  not_identifiable <- if ("Not Identifiable" %in% names(raw_cover)) as.numeric(raw_cover[["Not Identifiable"]]) else 0

  ground_cover <- raw_cover |>
    transmute(
      Plot_ID,
      bare_soil,
      leaf_litter,
      native_forbs,
      woody_mesic,
      woody_pyrophytic,
      native_grasses,
      invasive,
      moss_lichen,
      ferns,
      live_tree,
      woody_conifer,
      rock,
      not_identifiable
    ) |> 
    # convert all of the counts to decimal percentages
    mutate(across(-Plot_ID, ~ .x / 100)) |> 
    # make all NA values 0
    mutate(across(-Plot_ID, ~ ifelse(is.na(.x), 0, .x))) |> 
    # round to 2 decimal places
    mutate(across(-Plot_ID, ~ round(.x, 2)))

  write_csv(
    ground_cover,
    here("02_Data/processed/ch1_vars_ground_cover.csv"),
    na = ""
  )
  invisible(ground_cover)
}

build_ground_cover_output_vars()
