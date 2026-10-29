library(readr)
library(dplyr)
library(here)


output_vars_files <- c(
  "02_Data/processed/ch1_vars_canopy.csv",
  "02_Data/processed/ch1_vars_dem.csv",
  "02_Data/processed/ch1_vars_fuels.csv",
  "02_Data/processed/ch1_vars_ground_cover.csv",
  "02_Data/processed/ch1_vars_midstory_overstory.csv",
  "02_Data/processed/ch1_vars_soil.csv"
)

master_df <- NULL

for(file in output_vars_files){
  df <- read_csv(here(file))
  duplicate_ids <- df |>
    count(Plot_ID) |>
    filter(n > 1)
  if(nrow(duplicate_ids) > 0){
    stop("Duplicate Plot_ID values found in ", file, ": ", paste(duplicate_ids$Plot_ID, collapse = ", "))
  }
  # remove rows with plot IDs starting with "DANS_C"
  df <- df[!grepl("^DANS_C", df$Plot_ID), ]

  if(is.null(master_df)){
    master_df <- df
  } else {
    master_df <- full_join(master_df, df, by = "Plot_ID")
  }
}

# TODO Write metadata sheet with column names, units, and descriptions

column_order <- c(
  "Plot_ID",
  "lat_NAD83",
  "lon_NAD83",
  "elev",
  "slope",
  "aspect",
  "northness",
  "eastness",
  "beers_aspect",
  "tpi",
  "twi",
  "tpi_class",
  "aspect_class",
  "native_forbs",
  "native_grasses",
  "ferns",
  "woody_mesic",
  "woody_pyrophytic",
  "woody_conifer",
  "invasive",
  "bare_soil",
  "live_tree",
  "moss_lichen",
  "leaf_litter",
  "rock",
  "not_identifiable",
  "mid_pyro",
  "mid_mesic",
  "mid_conifer",
  "mid_total",
  "over_pyro",
  "over_mesic",
  "over_conifer",
  "over_total",
  "Mg_ha_1hr",
  "Mg_ha_10hr",
  "Mg_ha_100hr",
  "Mg_ha_FWD_total",
  "Mg_ha_CWD_sound",
  "Mg_ha_CWD_rotten",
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
  "thd",
  "Soil_ID",
  "Date_Soil_Collected",
  "pH",
  "P_Index",
  "K_Index",
  "Mg_Index",
  "Ca_Index",
  "B_kg_ha",
  "Mn_kg_ha",
  "Zn_kg_ha",
  "SO4-S_kg_ha",
  "OM_pct",
  "Buffer_pH",
  "P_sat_Pct",
  "CEC_meq_100g",
  "Base_Sat_Pct",
  "Lime_Blueberries",
  "Lime_Shade-Trees",
  "Lime_Ground-Covers"
)

# Reorder columns in master dataset
master_df <- master_df |> 
  select(all_of(column_order), everything()) |> 
  arrange(Plot_ID)

write_csv(master_df, here("02_Data/processed/ch1_vars_master.csv"), na = "")