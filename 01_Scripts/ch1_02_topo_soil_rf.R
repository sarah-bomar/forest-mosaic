#' @title soil and topo exploratory Random Forest
#' 

# 0. SETUP AND CONFIGURATION ----
library(tidyverse)
library(here)
library(corrplot)
library(randomForest)

master_df <- read_csv(here("02_Data/processed/ch1_vars_master.csv"))

# EXPLORATORY RANDOM FOREST FOR FEATURE IMPORTANCE ----


# Create a data frame with the response variables and calculate the ones that need to be calculated (e.g., proportion of woody_pyro and woody_mesic species in the ground cover, amount of native_forb+native_grasses+ferns in ground cover)
master_df <- master_df |> 
  mutate(mid_mesic_proportion = mid_mesic / mid_total,
         over_mesic_proportion = over_mesic / over_total,
         woody_regen = woody_pyrophytic + woody_mesic,
         native_plants = native_forbs + native_grasses + ferns)|> 
  mutate(OM_pct = case_when(
    OM_pct == "12+" ~ 12,
    TRUE ~ as.numeric(OM_pct)
  ))
response_vars <- c("mid_total", "mid_mesic_proportion", "over_total", "over_mesic_proportion", "woody_pyrophytic", "woody_mesic", "woody_regen", "native_plants", "DIFN") 

# 1. AREA 2: TOPOGRAPHY AND SOIL ----
topo_vars_cont <- c("elev", "northness", "eastness", "slope", "beers_aspect", "tpi", "twi")
topo_vars_class <- c("aspect_class", "tpi_class")
soil_vars <- c("pH", "P_Index", "K_Index", "Mg_Index", "Ca_Index","B_kg_ha", "Mn_kg_ha", "Zn_kg_ha", "SO4S_kg_ha", "OM_pct", "Buffer_pH", "P_sat_Pct", "CEC_meq_100g" , "Base_Sat_Pct")

# Correlation Plot; seperate for topo and soil

soil_cor_df <- master_df |> 
  select(soil_vars) |> 
  cor(use = "pairwise.complete.obs")

corrplot(soil_cor_df, method = "color", type = "upper", order = "hclust", tl.cex = 0.8, tl.col = "black")

soil_cor_long <- as.data.frame(as.table(soil_cor_df))
colnames(soil_cor_long) <- c("Var1", "Var2", "value")

topo_cor_df <- master_df |> 
  select(topo_vars_cont) |> 
  cor(use = "pairwise.complete.obs")
corrplot(topo_cor_df, method = "color", type = "upper", order = "hclust", tl.cex = 0.8, tl.col = "black")

topo_cor_long <- as.data.frame(as.table(topo_cor_df))
colnames(topo_cor_long) <- c("Var1", "Var2", "value")

response_cor_df <- master_df |> 
  select(response_vars) |> 
  cor(use = "pairwise.complete.obs")
corrplot(response_cor_df, method = "color", type = "upper", order = "hclust", tl.cex = 0.8, tl.col = "black")

response_cor_long <- as.data.frame(as.table(response_cor_df))
colnames(response_cor_long) <- c("Var1", "Var2", "value")

# set correlation threshold
threshold <- 0.7

# find pairs of variables with correlation above threshold and keep only one set of each combination (e.g., keep only Var1-Var2 and not Var2-Var1) so that there are no duplicate pairs and order by Var1
soil_pairs <- soil_cor_long |> 
  filter(abs(value) > threshold) |> 
  arrange(Var1) |> 
  filter(Var1 != Var2) |> 
  mutate(pair = pmap_chr(list(Var1, Var2), ~ paste(sort(c(...)), collapse = "-"))) |> 
  distinct(pair, .keep_all = TRUE) |> 
  select(Var1, Var2, value)
print(soil_pairs)

soil_selected_vars <- c("Base_Sat_Pct", "K_Index", "Mn_kg_ha", "SO4S_kg_ha", "OM_pct")

topo_pairs <- topo_cor_long |> 
  filter(abs(value) > threshold) |> 
  arrange(Var1) |> 
  filter(Var1 != Var2) |> 
  mutate(pair = pmap_chr(list(Var1, Var2), ~ paste(sort(c(...)), collapse = "-"))) |> 
  distinct(pair, .keep_all = TRUE) |> 
  select(Var1, Var2, value)
print(topo_pairs)
topo_selected_vars <- c("elev", "northness", "eastness", "slope", "beers_aspect", "tpi", "twi")

response_pairs <- response_cor_long |> 
  filter(abs(value) > threshold) |> 
  arrange(Var1) |> 
  filter(Var1 != Var2) |> 
  mutate(pair = pmap_chr(list(Var1, Var2), ~ paste(sort(c(...)), collapse = "-"))) |> 
  distinct(pair, .keep_all = TRUE) |> 
  select(Var1, Var2, value)
print(response_pairs)

# construct an exploratory random forest to find the most important variables for each response variable
abiotic_pred_df <- master_df |> 
  select(c(topo_selected_vars, soil_selected_vars, response_vars))

importance_summary <- list()
for (response in response_vars) {
  # remove all other response variables from the random forest data frame
  abiotic_rf_df <- abiotic_pred_df |> 
    select(-setdiff(response_vars, response))
  rf_model <- randomForest(as.formula(paste(response, "~ .")), data = abiotic_rf_df, importance = TRUE, na.action = na.omit)
  importance_values <- importance(rf_model) |> 
    as.data.frame() |> 
    rownames_to_column(var = "Variable") |> 
    arrange(desc(IncNodePurity))
  top_10 <- head(importance_values, 10)
  importance_summary[[response]] <- top_10
}
print(importance_summary)