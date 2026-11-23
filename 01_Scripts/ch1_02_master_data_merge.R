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

# Reorder columns in master dataset
master_df <- master_df |> 
  select(Plot_ID, everything()) |> 
  arrange(Plot_ID)

write_csv(master_df, here("02_Data/processed/ch1_vars_master.csv"), na = "")