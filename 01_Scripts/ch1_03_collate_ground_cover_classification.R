# Collate Ground Cover Point Classifications with Field Data
library(tidyverse)
library(fs)

# 1. Read field collection sheet and filter out 'C' plots first
field_df <- read_csv("02_Data/raw/ch1_2026_field_collection.csv") |>
  filter(toupper(trimws(Subsite)) != "C")

# 2. Function to summarize quadrat point cover and extract Plot_ID
process_quadrat_file <- function(path) {
  fname <- basename(path)

  # Strip prefix and suffix from filename to isolate Plot_ID (e.g. Dans_B1-1-2 or Dans_BG_1)
  clean_plot_id <- fname |>
    str_remove("^Summer2026_") |>
    str_remove("_Ground_warped_data\\.csv$")

  read_csv(path, show_col_types = FALSE) |>
    count(classification) |>
    mutate(
      percent_cover = (n / sum(n)) * 100,
      Plot_ID = clean_plot_id
    ) |>
    select(-n) |>
    pivot_wider(
      names_from = classification,
      values_from = percent_cover,
      values_fill = 0
    )
}

# 3. Process all quadrat files in folder
folder_path <- "02_Data/processed/ch1_quadrat_data"
file_paths <- dir_ls(folder_path, glob = "*.csv")

cover_summary_df <- map_dfr(file_paths, process_quadrat_file)

# 4. Join summary directly to field collection sheet on Plot_ID
collated_data <- field_df |>
  left_join(cover_summary_df, by = "Plot_ID")
#round all numeric columns to 2 decimal places
collated_data <- collated_data |>
  mutate_if(is.numeric, round, digits = 2)

# 5. Export finalized collated dataset
write_csv(collated_data, "02_Data/Processed/ch1_groundcover_field.csv")
