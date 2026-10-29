#' @title Prepare Raw soil dataset for merge with master dataset
#' @author Sarah Bomar

# 0. Setup and Configuration ----
library(dplyr)
library(readr)
library(stringr)
library(here)

raw_data <- read_csv(here("02_Data/raw/ch1_soil_test_reports/soil_test_report.csv"))
ids_cross_ref <- read_csv(here("02_Data/raw/ch1_plotid_soil_cross_reference.csv"))

# 1. Convert imperial variables to metric ----
# convert imp_vars which are in lbs/A to kg/ha
imp_vars <- c("B_lbs_A", "Mn_lbs_A", "Zn_lbs_A", "SO4-S_lbs_A")
for(var in imp_vars) {
  raw_data[[var]] <- raw_data[[var]] * 1.12085
  new_var_name <- str_replace(var, "_lbs_A", "_kg_ha")
  names(raw_data)[names(raw_data) == var] <- new_var_name
}

# 2. Adjust the raw_data so that there are entries for each plot ID using the ids_cross_ref ----
soil_data <- left_join(raw_data, ids_cross_ref, by = c("Field Name" = "Soil_ID")) |> 
  select(-"Lab No", -"Bag No", -"Points_Included", -"Date_Completed") |>
  rename("Soil_ID" = "Field Name") |> 
  # Move Plot_ID to the first column
    select(Plot_ID, everything())

# Write the CSV
write_csv(soil_data, here("02_Data/processed/ch1_vars_soil.csv"), na = "")
