# -------------------------------------------------------------------------
# CH2
# Stage 1: Regional Census and Multi-Tier Guild Parameterization
# Goal: Establish representative species list and define the biophysical envelopes for the guilds in the Ridge and Valley Ecoregion
# Sarah Bomar
# -------------------------------------------------------------------------

# SETUP -------------------------------------------------------------------
library(rFIA)
library(tidyverse)
library(data.table)
library(ggrepel)
library(rtry)

# First steps (FIA download and shapefile masking) in CH2_and_CH3_Data_Cleaning.R

# Source path configurations
source("utility-scripts/00_paths.R")


# 1.1: Load FIA Data ------------------------------------------------------


# Pull pre-clipped FIA data using universal path
csv_files <- list.files(fia_dir, pattern = "\\.csv$", full.names = TRUE)
fia_list <- lapply(csv_files, fread)
names(fia_list) <- gsub("\\.csv$", "", basename(csv_files))
class(fia_list) <- "FIA.Database"
fia <- fia_list



# 1.2: Identify Dominant Species ------------------------------------------


# Calculate absolute Basal Area per Acre (BAA) and Trees per Acre (TPA)
species_stats <- tpa(fia, bySpecies = TRUE)

# Remove Conifers
species_stats <- species_stats %>%
  separate(col = SCIENTIFIC_NAME, 
           into = c("Genus", "Species"), 
           sep = " ", 
           extra = "merge", 
           fill = "right")

genus_list <- unique(species_stats$Genus)
angiosperms <- c("Acer", "Aesculus", "Ailanthus", "Alnus", "Amelanchier", "Asimina", "Betula", "Carpinus", "Carya", "Castanea", "Catalpa", "Celtis", "Cercis", "Cornus", "Crataegus", "Diospyros", "Fagus", "Fraxinus", "Gleditsia", "Ilex", "Juglans", "Liquidambar", "Liriodendron", "Maclura", "Magnolia", "Malus", "Morus", "Nyssa", "Ostrya", "Oxydendrum", "Paulownia", "Platanus", "Populus", "Prunus", "Quercus", "Robinia", "Salix", "Sassafras", "Sorbus", "Tilia", "Ulmus", "Pyrus")

angiosperm_stats <- species_stats %>% 
  filter(Genus %in% angiosperms)

# Calculate Importance Value (IV)
# IV = (Relative Density + Relative Dominance)/2 * 100
final_importance <- angiosperm_stats %>% 
  unite("SCIENTIFIC_NAME", Genus, Species, sep = " ", remove = FALSE) %>% 
  filter(TPA > 0) %>% 
  mutate(
    Rel_Density = TPA / sum(TPA, na.rm = TRUE),
    Rel_Dom = BAA / sum(BAA, nr.rm = TRUE),
    Importance_Value = (Rel_Density + Rel_Dom) / 2 * 100
  ) %>% 
  select(COMMON_NAME, SCIENTIFIC_NAME, Importance_Value, BAA, TPA) %>% 
  arrange(desc(Importance_Value))

dominant_species <- final_importance %>% 
  arrange(desc(Importance_Value)) %>% 
  mutate(
    Cumulative_IV = cumsum(Importance_Value),
    # Create flag for species within the top 80% of forest structure
    Is_Dominant = ifelse(Cumulative_IV <= 80.0, TRUE, FALSE)
  ) %>% 
  filter(Is_Dominant == TRUE) %>% 
  select(-c(Is_Dominant, Cumulative_IV)) %>% 
  # Fix the Quercus prinus -> Quercus montana synonym
  mutate(SCIENTIFIC_NAME = str_replace(SCIENTIFIC_NAME, "Quercus prinus", "Quercus montana"))

write.csv(dominant_species, file.path(data_ch2, "dominant_species_stats.csv"), row.names = FALSE)



# 1.3 Knighton et al 2025 Imputed Trait Extractions -----------------------
# https://zenodo.org/records/15009207
# Load Knighton Matrix (.RDS format)

imputed_traits <- readRDS(file.path(paste0(ext_drive,"/Tree_Traits", sep = ""), "GlobalTrees_Traits_Median.RDS")) %>% 
  rename(SCIENTIFIC_NAME = spec.name) %>% 
  filter(SCIENTIFIC_NAME %in% dominant_species$SCIENTIFIC_NAME) %>% 
  select(SCIENTIFIC_NAME, gsmax, P12, P50, P88, rdmax, WUE, height, SLA, LeafN) %>% 
  rename_with(~ paste0("Imp_", .), -SCIENTIFIC_NAME)

write.csv(imputed_traits, file.path(data_ch2, "imputed_traits_dominants.csv"), row.names= FALSE)


# 1.4: XFT Empirical Validation -------------------------------------------
# Load full SFT CSV
xft_raw <- read.csv(file.path(paste0(ext_drive,"/Tree_Traits", sep = ""), "XFT_full_database_download_20260508-191844.csv"))

species <- c("Acer rubrum", "Quercus montana", "Quercus rubra", "Betula lenta", "Nyssa sylvatica", "Quercus alba", "Liriodendron tulipifera",  "Acer saccharum", "Prunus serotina", "Quercus velutina", "Quercus coccinea", "Carya glabra", "Fagus grandifolia", "Sassafras albidum", "Quercus prinus")

# Filter to species list
xft_dominant <- xft_raw %>% 
  unite("SCIENTIFIC_NAME", genus_gnr, species_gnr, sep = " ", remove = FALSE) %>% 
  filter(SCIENTIFIC_NAME %in% species)
write.csv(xft_dominant, file.path(data_ch2,"raw_xft_dominants.csv"), row.names = FALSE)

xft_strict <- xft_raw %>% 
  unite("SCIENTIFIC_NAME", genus_gnr, species_gnr, sep = " ", remove = FALSE) %>% 
  filter(SCIENTIFIC_NAME %in% species) %>% 
  filter(Plant.organ == "S") %>% 
  filter(Developmental.stage == "A") %>%
  filter(Curve == "S")
write.csv(xft_strict, file.path(data_ch2,"raw_xft_strict.csv"), row.names = FALSE)

xft_traits <- xft_raw %>%
  unite("SCIENTIFIC_NAME", genus_gnr, species_gnr, sep = " ", remove = FALSE) %>%
  filter(SCIENTIFIC_NAME %in% species) %>%
  # Strict quality: Stems only, no seedlings
  filter(Plant.organ == "S") %>% 
  filter(Developmental.stage == "A") %>%
  filter(Curve == "S") %>% 
  group_by(SCIENTIFIC_NAME) %>%
  summarise(
    XFT_P50 = median(P50, na.rm = TRUE),
    XFT_P12 = median(P12, na.rm = TRUE),
    XFT_P88 = median(P88, na.rm = TRUE),
    XFT_P50_SD = sd(P50, na.rm = TRUE),
    .groups = 'drop'
  ) %>% 
  mutate(SCIENTIFIC_NAME = str_replace(SCIENTIFIC_NAME, "Quercus prinus", "Quercus montana"))

# Evaluate differences between XFT values and Knighton imputed values
eval_data <- imputed_traits %>% 
  inner_join(xft_traits, by = "SCIENTIFIC_NAME") %>% 
  mutate(
    P50_Error = Imp_P50 - XFT_P50,
    Abs_Error = abs(P50_Error)
  )
write.csv(eval_data, file.path(data_ch2, "knighton_xft_evaluation.csv"), row.names = FALSE)

## Calculate accuracy metrics
acc_metrics <- eval_data %>% 
  summarise(
    Mean_Bias = mean(P50_Error, na.rm = TRUE),
    RMSE = sqrt(mean(P50_Error^2, na.rm = TRUE)),
    Correlation = cor(Imp_P50, XFT_P50, method = "pearson")
  )
print(acc_metrics)

## Difference visualization
ggplot(eval_data, aes(x = XFT_P50, y = Imp_P50)) +
  # 1. Identity Line (Ideally, all points sit here)
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", color = "grey50", linewidth = 0.8) + 
  
  # 2. Points: Color reflects the Absolute Error
  geom_point(aes(size = 2, color = Abs_Error), alpha = 0.7) +
  
  # 3. Built-in Gradient: Low = Blue (Safe), High = Red (Danger/Error)
  scale_color_gradient(low = "blue", high = "red", name = "Abs. Error (MPa)") +
  
  # 5. Non-overlapping labels for species
  geom_text_repel(aes(label = SCIENTIFIC_NAME), 
                  size = 3, 
                  fontface = "italic",
                  box.padding = 0.5,
                  point.padding = 0.3,
                  max.overlaps = 20) +
  
  # 6. Formatting
  labs(
    title = "Hydraulic Model Validation: Predicted vs. Observed P50",
    subtitle = paste0("RMSE: ", round(acc_metrics$RMSE, 3), " MPa | Blue = High Accuracy, Red = High Error"),
    x = "XFT Observed Stem P50 (MPa)",
    y = "Knighton Imputed P50 (MPa)"
  ) +
  theme_bw() +
  theme(
    legend.position = "right",
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold")
  )
# Liriodendron tulipifera is by far the most difference between the two datasets