# Brown Plots
# Libraries ----
library(tidyverse)

# Load Data ----
raw <- read.csv("Field Data/Brown Transects/Brown_Transect_Data.csv")
quadrat <- read.csv("Field Data/Brown Transects/Brown_byQuadrat.csv")
subsite <- read.csv("Field Data/Brown Transects/Brown_bySubsite.csv")
treatment <- read.csv("Field Data/Brown Transects/Brown_byTreatment.csv")

# Bar chart grouped by Plot_ID, colored by Size_Class 
ggplot(kg_per_ha, aes(x = Plot_ID, y = Kg_per_Ha, fill = Size_Class)) +
  geom_bar(stat = "identity", position = "dodge") +
  geom_text(aes(label = n), position = position_dodge(width = 0.9), vjust = -0.5) +
  labs(title = "kg per Hectare by Quadrat", x = "Transect_Quadrat", y = "kg per Hectare") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
# Boxplot of kg per ha by size class
ggplot(kg_per_ha, aes(x = Size_Class, y = Kg_per_Ha)) +
  geom_boxplot() +
  labs(title = "kg per Hectare by Size Class", x = "Size Class", y = "kg per Hectare") +
  theme_minimal()

# Duff and Fuel by quadrat
quadrat_duff_fuel <- tpa_quadrat_duff_fuel[, c("Transect", "Quadrat", "Ground", "n", "sum_cm", "sum_in", "av_cm", "av_in")]
# Combine transect & quadrat into plot id
quadrat_duff_fuel <- quadrat_duff_fuel %>%
  mutate(Plot_ID = paste0(Transect, "_", Quadrat)) %>%
  select(-Transect, -Quadrat)

# Bar chart grouped by plot_id and colored by ground
ggplot(quadrat_duff_fuel, aes(x = Plot_ID, y = av_cm, fill = Ground)) +
  geom_bar(stat = "identity", position = "dodge") +
  labs(title = "Average cm by Quadrat", x = "Transect_Quadrat", y = "cm") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
# Boxplot of average cm by ground
ggplot(quadrat_duff_fuel, aes(x = Ground, y = av_cm)) +
  geom_boxplot() +
  labs(title = "Average cm by Ground", x = "Ground", y = "cm") +
  theme_minimal()




kg_per_ha_binned <- kg_per_ha_binned %>%
  
  burned <- kg_per_ha_binned %>%
  filter(grepl("B", Plot_ID))

unburned <- kg_per_ha_binned %>%
  filter(grepl("U", Plot_ID))

# Bar chart of kg per ha by site and treatment, colored by size class
ggplot(kg_per_ha_binned, aes(x = Site, y = Kg_per_Ha, fill = Size_Class)) +
  geom_bar(stat = "identity", position = "dodge") +
  facet_wrap(~ Treatment) +
  labs(title = "kg per Hectare by Site and Treatment", x = "Site", y = "kg per Hectare") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


# Poster Plot ----
## Sideling Hill B1 & U1
setwd("~/Library/CloudStorage/GoogleDrive-sarah.bomar@umces.edu/My Drive/Dissertation Data and Analysis/Field Data/Brown Transects")
Brown_bySubsite <- read_csv("Brown_bySubsite.csv")
dat <- Brown_bySubsite %>% 
  subset(Site == "SHCP" & Subsite %in% c("B1", "U1")) %>% 
  group_by(Subsite) %>% 
  mutate(duff_av_cm = mean(duff_av_cm)) %>% 
  mutate(fuel_av_cm = mean(fuel_av_cm)) %>% 
  mutate(hr1 = sum(hr1)) %>% 
  mutate(hr10 = sum(hr10)) %>% 
  mutate(hr100 = sum(hr100)) %>% 
  mutate(R_3 = sum(R_3)) %>% 
  mutate(S_3 = sum(S_3))
View(dat)  

dat_B1 <- Brown_bySubsite %>% 
  subset(Site == "SHCP" & Subsite =="B1")
dat_U1 <- Brown_bySubsite %>% 
  subset(Site == "SHCP" & Subsite =="U1")

subsite_B1 <- "B1"
duff_B1 <- mean(dat_B1$duff_av_cm)
fuel_B1 <- mean(dat_B1$fuel_av_cm)
hr1_B1 <- sum(dat_B1$hr1)
hr10_B1 <- sum(dat_B1$hr10)
hr100_B1 <- sum(dat_B1$hr100)
R3_B1 <- sum(dat_B1$R_3)
S3_B1 <- sum(dat_B1$S_3)
Large_B1 <- sum(R3_B1, S3_B1)

subsite_U1 <- "U1"
duff_U1 <- mean(dat_U1$duff_av_cm)
fuel_U1 <- mean(dat_U1$fuel_av_cm)
hr1_U1 <- sum(dat_U1$hr1)
hr10_U1 <- sum(dat_U1$hr10)
hr100_U1 <- sum(dat_U1$hr100)
R3_U1 <- sum(dat_U1$R_3)
S3_U1 <- sum(dat_U1$S_3)
Large_U1 <- sum(R3_U1, S3_U1)

poster_woody <- tibble(
  Subsite = c(subsite_B1, subsite_B1, subsite_B1, subsite_B1, subsite_U1, subsite_U1, subsite_U1, subsite_U1),
  Size_Class = c("1 hr", "10 hr", "100 hr", "Large", "1 hr", "10 hr", "100 hr", "Large"),
  Fuel_Load = c(hr1_B1, hr10_B1, hr100_B1, Large_B1, hr1_U1, hr10_U1, hr100_U1, Large_U1)
)

poster_other <- tibble(
  Subsite = c(subsite_B1, subsite_B1, subsite_U1, subsite_U1),
  Type = c("Duff", "Fuel", "Duff", "Fuel"),
  Height = c(duff_B1, fuel_B1, duff_U1, fuel_U1)
)

ggplot(poster_woody, aes(fill=Size_Class, y=Fuel_Load, x=Subsite)) + 
  geom_bar(position="stack", stat="identity") +
  ggtitle("Woody Fuel Loads") +
  theme_minimal() +
  xlab("")

ggplot(poster_other, aes(fill = Type, y = Height, x = Subsite))+
  geom_bar(position = "dodge", stat = "identity") +
  ggtitle("Other Fuel Loads") +
  theme_minimal() +
  xlab("")
