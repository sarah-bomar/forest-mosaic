# ----
# Quick analysis pre- micro topography, canopy openness, and soil data
# ----

# Step 1; my 2 data frames have duplicated sections, and I want to get rid of the field estimates of ground cover
fuel <- read_csv("02_Data/processed/ch1_2026_fuel_loading.csv")
ground <- read_csv("02_Data/processed/ch1_groundcover_field.csv")

# Remove field fuel estimates and ground cover field estimations
fuel <- fuel |>
  select(all_of(c(
    "Site",
    "Subsite",
    "Transect",
    "Quadrat",
    "Plot_ID",
    "Slope",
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
    "fuel_height_cm"
  )))

# Remove field ground cover estimates

ground <- ground |>
  select(all_of(c(
    "Site",
    "Subsite",
    "Transect",
    "Quadrat",
    "Plot_ID",
    "Bare Soil",
    "Leaf Litter",
    "Native Forbs",
    "Woody Mesic",
    "Woody Pyrophytic",
    "Native Grasses",
    "Invasive",
    "Moss and Lichen",
    "Ferns",
    "Live Tree",
    "UNCLASSIFIED",
    "Woody Conifer",
    "Woody Coniferous"
  )))

#Woody Conifer and woody coniferous should be the same thing. Move any value in woody coniferous and add it to the woody conifer column, then remove the woody coniferous column
# And update all column names with spaces to underscores
ground <- ground |>
  mutate(`Woody Conifer` = `Woody Conifer` + `Woody Coniferous`) |>
  select(-`Woody Coniferous`) |>
  rename_with(~ gsub(" ", "_", .), everything())

# Merge the fuel and ground datasets by Plot_ID
merged_data <- merge(
  fuel,
  ground,
  by = c("Plot_ID", "Site", "Subsite", "Transect", "Quadrat"),
  all.x = TRUE
)
glimpse(merged_data)

# Double check that the total ground cover is 100% for each row
merged_data <- merged_data |>
  rowwise() |>
  mutate(
    total_ground_cover = sum(
      c_across(all_of(c(
        "Bare_Soil",
        "Leaf_Litter",
        "Native_Forbs",
        "Woody_Mesic",
        "Woody_Pyrophytic",
        "Native_Grasses",
        "Invasive",
        "Moss_and_Lichen",
        "Ferns",
        "Live_Tree",
        "UNCLASSIFIED",
        "Woody_Conifer"
      ))),
      na.rm = TRUE
    )
  ) |>
  ungroup()
glimpse(merged_data)

merged_data <- merged_data |>
  select(-total_ground_cover)

write.csv(
  merged_data,
  "02_Data/processed/ch1_2026_fuel_groundcover.csv",
  row.names = FALSE
)
