# 0. Setup ----
library(readr)
library(tidyr)
library(dplyr)
library(stringr)
library(fs)
library(here)

# quadrats with >20% "Not Identifiable" points get NA for cover metrics
max_unid_prop <- .20
gc_veg_cols <- c(
  "native_forbs", "native_grasses", "ferns",
  "woody_mesic", "woody_pyrophytic", "woody_conifer",
  "invasive", "moss_lichen"
)

# 1. Read plot list from field collection datasheet ----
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

# 2. Read warmed quadrat point-classification CSV's ----
quadrat_files <- dir_ls(
  here("02_Data/processed/ch1_quadrat_data"),
  glob = "*.csv"
)

all_points <- read_csv(
  quadrat_files,
  id = "file_path",
  show_col_types = FALSE
) |> 
  transmute(
    Plot_ID = basename(file_path) |>
      str_remove("^Summer2026_") |>
      str_remove("_Ground_warped_data\\.csv$"),
    classification = str_squish(classification)
  ) |>
  filter(!is.na(classification))

# 3. Check Not Idenifiable point counts per quadrat
quadrat_qc <- all_points |> 
  group_by(Plot_ID) |> 
  summarise(
    n_total = n(),
    n_unid = sum(classification == "Not Identifiable"),
    n_ident = n_total - n_unid,
    not_identifiable = if_else(n_total >0, n_unid / n_total, NA_real_),
    valid_quadrat = !is.na(not_identifiable) & n_ident > 0 & not_identifiable <= max_unid_prop,
    .groups = "drop"
  )

# 4. Calculate cover proportions out of identifiable points ----
wide_cover <- all_points |>
  filter(classification != "Not Identifiable") |>
  count(Plot_ID, classification, name = "n") |>
  left_join(quadrat_qc |> select(Plot_ID, n_ident, valid_quadrat), by = "Plot_ID") |>
  mutate(prop_cover = if_else(valid_quadrat, n / n_ident, NA_real_)) |>
  select(Plot_ID, classification, prop_cover) |>
  pivot_wider(
    names_from = classification,
    values_from = prop_cover,
    values_fill = 0
  )

# Make sure all expected raw class columns exist
expected_classes <- tibble(
  `Bare Soil`        = numeric(),
  `Leaf Litter`      = numeric(),
  `Native Forbs`     = numeric(),
  `Woody Mesic`      = numeric(),
  `Woody Pyrophytic` = numeric(),
  `Native Grasses`   = numeric(),
  `Invasive`         = numeric(),
  `Moss and Lichen`  = numeric(),
  `Ferns`            = numeric(),
  `Live Tree`        = numeric(),
  `Woody Conifer`    = numeric(),
  `Woody Coniferous` = numeric(),
  `Rock`             = numeric()
)

raw_cover <- quadrat_qc |>
  select(Plot_ID, valid_quadrat, not_identifiable) |>
  left_join(bind_rows(expected_classes, wide_cover), by = "Plot_ID")

# Warn if any photo CSV filename does not match a Plot_ID in ch1_2026_field_collection
unmatched_photos <- anti_join(raw_cover, field_key, by = "Plot_ID")
if(nrow(unmatched_photos) > 0) {
  warning(
    "Photo files not found in field_key: ",
    paste(unmatched_photos$Plot_ID, collapse = ", ")
  )
}

# Join to field_key (keep missing photos as NA) and build final columns
raw_class_cols <- names(expected_classes)

ground_cover <- field_key |> 
  left_join(raw_cover, by = "Plot_ID") |> 
  mutate(
    across(
      all_of(raw_class_cols),
      ~ if_else(coalesce(valid_quadrat, FALSE), coalesce(.x, 0), NA_real_)
    )
  ) |> 
  transmute(
    Plot_ID,
    bare_soil        = `Bare Soil`,
    leaf_litter      = `Leaf Litter`,
    native_forbs     = `Native Forbs`,
    native_grasses   = `Native Grasses`,
    ferns            = `Ferns`,
    herb_total       = native_forbs + native_grasses + ferns,
    woody_mesic      = `Woody Mesic`,
    woody_pyrophytic = `Woody Pyrophytic`,
    woody_conifer    = `Woody Conifer` + `Woody Coniferous`,
    invasive         = `Invasive`,
    live_tree        = `Live Tree`,
    moss_lichen      = `Moss and Lichen`,
    rock             = `Rock`,
    not_identifiable
  ) |>
  rowwise() |>
  mutate(
    veg_sum = sum(c_across(all_of(gc_veg_cols))),
    gc_hill_q0 = if_else(
      is.na(veg_sum),
      NA_real_,
      as.numeric(sum(c_across(all_of(gc_veg_cols)) > 0))
    ),
    gc_hill_q1 = if_else(
      is.na(veg_sum) | veg_sum <= 0,
      NA_real_,
      {
        p <- c_across(all_of(gc_veg_cols)) / veg_sum
        p <- p[p > 0]
        exp(-sum(p * log(p)))
      }
    ),
    gc_hill_q2 = if_else(
      is.na(veg_sum) | veg_sum <= 0,
      NA_real_,
      {
        p <- c_across(all_of(gc_veg_cols)) / veg_sum
        1 / sum(p^2)
      }
    )
  ) |>
  ungroup() |>
  select(-veg_sum) |>
  mutate(across(-Plot_ID, ~ round(.x, 2)))

write_csv(
  ground_cover,
  here("02_Data/processed/ch1_vars_ground_cover.csv"),
  na = ""
)