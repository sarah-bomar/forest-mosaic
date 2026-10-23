library(readr)
library(dplyr)
library(here)


output_vars_files <- c(
  "02_Data/processed/ch1_vars_canopy.csv",
  "02_Data/processed/ch1_vars_dem.csv",
  "02_Data/processed/ch1_vars_fuels.csv",
  "02_Data/processed/ch1_vars_ground_cover.csv",
  "02_Data/processed/ch1_vars_midstory_overstory.csv"
# //  , "02_Data/processed/ch1_vars_soil.csv"
)

for(file in output_vars_files){
  df <- read_csv(here(file))
  if(!exists("master_df")){
    master_df <- df
  } else {
    master_df <- full_join(master_df, df, by = "Plot_ID")
  }
}

# TODO UPDATE WITH SOIL NAMES
# TODO Write metadata sheet with column names, units, and descriptions

column_order <- c(
  "Plot_ID",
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
  "bare_soil",
  "leaf_litter",
  "native_forbs",
  "woody_mesic",
  "woody_pyrophytic",
  "native_grasses",
  "invasive",
  "moss_lichen",
  "ferns",
  "live_tree",
  "woody_conifer",
  "rock",
  "not_identifiable",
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
  "fuel_height_cm",
  "Le",
  "L",
  "LX",
  "LXG1",
  "LXG2",
  "DIFN",
  "MTA.ell",
  "x",
  "thd"
)

# Reorder columns in master dataset
master_df <- master_df |> 
  select(all_of(column_order), everything())

write_csv(master_df, here("02_Data/processed/ch1_vars_master.csv"), na = "")