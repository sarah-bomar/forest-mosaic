#' @title AGU Poster Figures

# 0. SETUP AND CONFIGURATION ----
library(tidyverse)
library(here)
library(corrplot)
library(ggrepel)
library(patchwork)

master_df <- read_csv(here("02_Data/processed/ch1_vars_master.csv")) 
master_df <- master_df |> 
  mutate(
    unit = substr(Plot_ID, 6, 7),
    # SHCP is split into two distinct sites by unit pair
    site = case_when(
      substr(Plot_ID, 1, 4) == "SHCP" & unit %in% c("B1", "U1") ~ "SHCP1",
      substr(Plot_ID, 1, 4) == "SHCP" & unit %in% c("B2", "U2") ~ "SHCP2",
      TRUE ~ substr(Plot_ID, 1, 4)
    ),
    treatment = ifelse(grepl("B", substr(Plot_ID, 6, 6)), "Burned", "Unburned"),
    site_unit = paste(site, unit, sep = "_"),
    mid_mesic_proportion = mid_mesic / mid_total,
         over_mesic_proportion = over_mesic / over_total,
         woody_regen = woody_pyrophytic + woody_mesic,
         native_plants = native_forbs + native_grasses + ferns
  )

response_vars <- c("mid_total", "mid_mesic_proportion", "over_total", "over_mesic_proportion", "woody_pyrophytic", "woody_mesic", "woody_regen", "native_plants", "DIFN") 

# 1. ABIOTIC BASELINE (SOIL & TOPOGRAPHY) ----
## VARIABLE SELECTION ----
topo_vars_cont <- c("elev", "northness", "eastness", "slope", "beers_aspect", "tpi", "twi")
topo_vars_class <- c("aspect_class", "tpi_class")
soil_vars <- c("pH", "P_Index", "K_Index", "Mg_Index", "Ca_Index","B_kg_ha", "Mn_kg_ha", "Zn_kg_ha", "SO4S_kg_ha", "Buffer_pH", "P_sat_Pct", "CEC_meq_100g" , "Base_Sat_Pct")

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

soil_selected_vars <- c("Base_Sat_Pct", "P_sat_Pct", "K_Index", "Mn_kg_ha", "SO4S_kg_ha")

topo_pairs <- topo_cor_long |> 
  filter(abs(value) > threshold) |> 
  arrange(Var1) |> 
  filter(Var1 != Var2) |> 
  mutate(pair = pmap_chr(list(Var1, Var2), ~ paste(sort(c(...)), collapse = "-"))) |> 
  distinct(pair, .keep_all = TRUE) |> 
  select(Var1, Var2, value)
print(topo_pairs)
topo_selected_vars <- c("elev", "slope", "beers_aspect", "tpi", "twi")

response_pairs <- response_cor_long |> 
  filter(abs(value) > threshold) |> 
  arrange(Var1) |> 
  filter(Var1 != Var2) |> 
  mutate(pair = pmap_chr(list(Var1, Var2), ~ paste(sort(c(...)), collapse = "-"))) |> 
  distinct(pair, .keep_all = TRUE) |> 
  select(Var1, Var2, value)
print(response_pairs)


## PCA to visually seperate sites based on abiotic conditions ----
abiotic_data <- master_df |> 
  select(c(Plot_ID, site, treatment, site_unit, topo_selected_vars, soil_selected_vars)) |> 
  na.omit()

pca_result <- prcomp(abiotic_data |> select(-c(Plot_ID, site, treatment, site_unit)), center = TRUE, scale. = TRUE)

# bind pc scores back to data for plotting
pca_df <- abiotic_data |> 
  bind_cols(as_tibble(pca_result$x))

# determine the strongest drivers
pca_loadings_ranked <- as.data.frame(pca_result$rotation) |> 
  rownames_to_column(var = "variable") |> 
  mutate(
    vector_length = sqrt(PC1^2 + PC2^2),
  ) |> 
  arrange(desc(vector_length))
print(pca_loadings_ranked)

# extract key variable loadings to make arrows
key_vars <- c("Base_Sat_Pct", " P_sat_Pct", "Mn_kg_ha", "SO4S_kg_ha", "elev", "slope", "twi")

# create a data frame for the loadings of the key variables
pca_loadings <- as.data.frame(pca_result$rotation) |>
  rownames_to_column(var = "variable") |>
  filter(variable %in% key_vars) |>
  select(variable, PC1, PC2) |> 
  # scale the loadings for better visualization (optional)
  mutate(
    PC1 = PC1 * 5,  # Adjust the scaling factor as needed
    PC2 = PC2 * 5   # Adjust the scaling factor as needed
  )

# Build the plot with all plot_ids plotted
pca_plot <- ggplot() +
  
  # Plot site points
  geom_point(data = pca_df, aes(x = PC1, y = PC2, color = site, shape = treatment), size = 2.5, alpha = 0.7) +
  
  # Add arrows for variable loadings
  geom_segment(data = pca_loadings, aes(x = 0, y = 0, xend = PC1, yend = PC2), arrow = arrow(length = unit(0.2, "cm")), color = "black", linewidth = 0.8) +
  
  # Add variable labels
  geom_text_repel(data = pca_loadings, aes(x = PC1, y = PC2, label = variable), color = "black", fontface = "bold", size = 4, box.padding = 0.4) +
  scale_color_brewer(palette = "Set1") +
  theme_minimal() +
  labs(
    title = "Site Topographic and Edaphic Variability",
    x = paste0("PC1 (", round(summary(pca_result)$importance[2,1]*100, 1), "%)"),
    y = paste0("PC2 (", round(summary(pca_result)$importance[2,2]*100, 1), "%)"))

print(pca_plot)

## PCA: TRANSECT PLOTS ONLY ----
# Poster palette (base colors + tints toward white for additional sites)
poster_cols <- c("#D47A34", "#4A3D01", "#52606D", "#E8CF79")
tint <- function(col, f) colorRampPalette(c(col, "white"))(101)[round(f * 100) + 1]
site_cols <- c(
  DANS = poster_cols[1], FINZ = poster_cols[2], FTHI = poster_cols[3],
  SHCP1 = poster_cols[4], SHCP2 = tint(poster_cols[1], 0.55), WARR = tint(poster_cols[3], 0.55)
)

# Transect IDs look like SITE_B1-2-3; other IDs (e.g., DANS_BG_1) are excluded
transect_pat <- "^[A-Z]+_[BU]\\d-\\d+-\\d+$"
pca_vars_all <- c(topo_selected_vars, soil_selected_vars)
key_vars_fixed <- c("Base_Sat_Pct", "P_sat_Pct", "Mn_kg_ha", "SO4S_kg_ha", "elev", "slope", "twi")

run_pca <- function(df, vars) {
  d <- df |>
    filter(str_detect(Plot_ID, transect_pat)) |>
    select(Plot_ID, site, treatment, site_unit, all_of(vars)) |>
    na.omit()
  p <- prcomp(d |> select(all_of(vars)), center = TRUE, scale. = TRUE)
  list(data = d, pca = p, scores = bind_cols(d, as_tibble(p$x)))
}

pca_biplot <- function(res, vars, title, scale_f = 5) {
  imp <- summary(res$pca)$importance[2, 1:2] * 100
  ld <- as.data.frame(res$pca$rotation) |>
    rownames_to_column("variable") |>
    filter(variable %in% vars) |>
    mutate(PC1 = PC1 * scale_f, PC2 = PC2 * scale_f)
  ggplot() +
    geom_point(data = res$scores, aes(PC1, PC2, color = site, shape = treatment), size = 2.5, alpha = 0.8) +
    geom_segment(data = ld, aes(x = 0, y = 0, xend = PC1, yend = PC2), arrow = arrow(length = unit(0.2, "cm")), color = "black", linewidth = 0.8) +
    geom_text_repel(data = ld, aes(PC1, PC2, label = variable), fontface = "bold", size = 4, box.padding = 0.4) +
    scale_color_manual(values = site_cols) +
    theme_minimal() +
    labs(title = title, x = sprintf("PC1 (%.1f%%)", imp[1]), y = sprintf("PC2 (%.1f%%)", imp[2]))
}

pca_transect <- run_pca(master_df, pca_vars_all)
pca_transect_topo <- run_pca(master_df, topo_selected_vars)

# Compare variable ranking (vector length in PC1-PC2) between all-plot and transect-only fits
pca_rank_compare <- full_join(
  as.data.frame(pca_result$rotation) |> rownames_to_column("variable") |>
    transmute(variable, len_all = sqrt(PC1^2 + PC2^2), rank_all = rank(-len_all)),
  as.data.frame(pca_transect$pca$rotation) |> rownames_to_column("variable") |>
    transmute(variable, len_transect = sqrt(PC1^2 + PC2^2), rank_transect = rank(-len_transect)),
  by = "variable"
) |>
  arrange(rank_transect)
print(pca_rank_compare)

pca_plot_transect <- pca_biplot(pca_transect, key_vars_fixed, "Transect Plots: Topographic and Edaphic Variability")
print(pca_plot_transect)

pca_plot_transect_topo <- pca_biplot(pca_transect_topo, topo_selected_vars, "Transect Plots: Topographic Variability Only", scale_f = 3)
print(pca_plot_transect_topo)


## ANOMALIES ----
plot_data <- master_df |> 
  select(c(Plot_ID, site, treatment, unit, site_unit, topo_selected_vars, soil_selected_vars)) |>
  pivot_longer(cols = -c(Plot_ID, site, treatment, unit, site_unit), names_to = "variable", values_to = "value") |> 
  drop_na(value) |> 

  # 1. Calculate Global Anomalies (combo of all sites centered at 0)
  group_by(variable) |>
  mutate(
    Global_Mean = mean(value, na.rm = TRUE),
    Global_SD = sd(value, na.rm = TRUE),
    Diff_Global = value - Global_Mean,
    Rel_Global = ((value - Global_Mean)/ abs(Global_Mean)) * 100,
    Z_Global = (value - Global_Mean) / Global_SD
  ) |> 
  
  # 2. Calculate Site Anomalies (centered at site mean)
  group_by(variable, site) |>
  mutate(
    Site_Mean = mean(value, na.rm = TRUE),
    Site_SD = sd(value, na.rm = TRUE),
    Diff_Site = value - Site_Mean,
    Rel_Site = ((value - Site_Mean)/ abs(Site_Mean)) * 100,
    Z_Site = (value - Site_Mean) / Site_SD
  ) |>
  # 3. Calculate Unit Anomalies (centers each unit at 0)
  group_by(variable, site, unit) |>
  mutate(
    Unit_Mean = mean(value, na.rm = TRUE),
    Unit_SD = sd(value, na.rm = TRUE),
    Diff_Unit = value - Unit_Mean,
    Rel_Unit = ((value - Unit_Mean)/ abs(Unit_Mean)) * 100,
    Z_Unit = (value - Unit_Mean) / Unit_SD
  ) |>
  ungroup()

#### 1. SITE VARIATION FROM GLOBAL MEAN ----
# 1A. Original Units (Diff_Global)
p1a <- ggplot(plot_data, aes(x = site, y = Diff_Global, color = site)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alphe = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alphs = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "1A. Site Variation from Global Mean (Original Units)")
print(p1a)

# 1B. Percent Difference (Rel_Global)
p1b <- ggplot(plot_data, aes(x = site, y = Rel_Global, color = site)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "1B. Site Variation from Global Mean (Percent Difference)")
print(p1b)

# 1C. Z-Score (Z_Global)
p1c <- ggplot(plot_data, aes(x = site, y = Z_Global, color = site)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "1C. Site Variation from Global Mean (Z-Score)")
print(p1c)

#### 2. SITE VARIATION FROM SITE MEAN ----
# 2A. Original Units (Diff_Site)
p2a <- ggplot(plot_data, aes(x = site, y = Diff_Site, color = site)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "2A. Site Variation from Site Mean (Original Units)")
print(p2a)

# 2B. Percent Difference (Rel_Site)
p2b <- ggplot(plot_data, aes(x = site, y = Rel_Site, color = site)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "2B. Site Variation from Site Mean (Percent Difference)")
print(p2b)

# 2C. Z-Score (Z_Site)
p2c <- ggplot(plot_data, aes(x = site, y = Z_Site, color = site)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "2C. Site Variation from Site Mean (Z-Score)")
print(p2c)

#### 3. SITE X UNIT VARIATION FROM GLOBAL MEAN ----
# 3A. Original Units (Diff_Global)
p3a <- ggplot(plot_data, aes(x = site_unit, y = Diff_Global, color = site, shape = treatment)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "3A. Site x Unit Variation from Global Mean (Original Units)")
print(p3a)

# 3B. Percent Difference (Rel_Global)
p3b <- ggplot(plot_data, aes(x = site_unit, y = Rel_Global, color = site, shape = treatment)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "3B. Site x Unit Variation from Global Mean (Percent Difference)")
print(p3b)

# 3C. Z-Score (Z_Global)
p3c <- ggplot(plot_data, aes(x = site_unit, y = Z_Global, color = site, shape = treatment)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "3C. Site x Unit Variation from Global Mean (Z-Score)")
print(p3c)

#### 4. SITE X UNIT VARIATION FROM SITE MEAN ----
# 4A. Original Units (Diff_Site)
p4a <- ggplot(plot_data, aes(x = site_unit, y = Diff_Site, color = site, shape = treatment)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "4A. Site x Unit Variation from Site Mean (Original Units)")
print(p4a)

# 4B. Percent Difference (Rel_Site)
p4b <- ggplot(plot_data, aes(x = site_unit, y = Rel_Site, color = site, shape = treatment)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "4B. Site x Unit Variation from Site Mean (Percent Difference)")
print(p4b)

# 4C. Z-Score (Z_Site)
p4c <- ggplot(plot_data, aes(x = site_unit, y = Z_Site, color = site, shape = treatment)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "4C. Site x Unit Variation from Site Mean (Z-Score)")
print(p4c)
  
#### 5. SITE X UNIT VARIATION FROM UNIT MEAN ----
# 5A. Original Units (Diff_Unit)
p5a <- ggplot(plot_data, aes(x = site_unit, y = Diff_Unit, color = site, shape = treatment)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "5A. Site x Unit Variation from Unit Mean (Original Units)")
print(p5a)

# 5B. Percent Difference (Rel_Unit)
p5b <- ggplot(plot_data, aes(x = site_unit, y = Rel_Unit, color = site, shape = treatment)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "5B. Site x Unit Variation from Unit Mean (Percent Difference)")
print(p5b)

# 5C. Z-Score (Z_Unit)
p5c <- ggplot(plot_data, aes(x = site_unit, y = Z_Unit, color = site, shape = treatment)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_jitter(alpha = 0.2, width = 0.15)+
  stat_summary(fun.data = mean_se, geom = "crossbar", width = 0.6, alpha = 0.4, color="black")+
  facet_wrap(~variable, scales = "free_y")+
  theme_minimal()+
  theme(legend.position = "none")+
  labs(title = "5C. Site x Unit Variation from Unit Mean (Z-Score)")
print(p5c)


# 2. DUFF & FUELS ----
fuel_vars <- c("Mg_ha_1hr", "Mg_ha_10hr", "Mg_ha_100hr", "Mg_ha_FWD_total", "Mg_ha_CWD_sound", "Mg_ha_CWD_rotten", "Mg_ha_CWD_total", "Mg_ha_woody_total", "duff_depth_cm", "fuel_height_cm")

## 1. DUFF & FUELS ----
duff_fh_summary <- master_df |> 
  group_by(site, treatment) |> 
  summarize(
    mean_duff = mean(duff_depth_cm, na.rm = TRUE),
    se_duff = sd(duff_depth_cm, na.rm = TRUE) / sqrt(n()),
    mean_ht = mean(fuel_height_cm, na.rm = TRUE),
    se_ht = sd(fuel_height_cm, na.rm = TRUE) / sqrt(n())
  ) |> 
  ungroup()

p_duff <- ggplot(duff_fh_summary, aes(x = site, y = mean_duff, color = treatment)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.7) +
  geom_errorbar(aes(ymin = mean_duff - se_duff, ymax = mean_duff + se_duff), position = position_dodge(width = 0.8), width = 0.2) +
  theme_minimal() +
  labs(title = "Mean Duff Depth by Site and Treatment", x = "Site", y = "Mean Duff Depth (cm)") +
  scale_color_brewer(palette = "Set1") +
  theme(legend.position = "top")
print(p_duff)

## Duff percent change by burned/unburned unit pair (transect plots) ----
duff_pairs <- master_df |>
  filter(str_detect(Plot_ID, transect_pat)) |>
  mutate(pair = str_extract(unit, "\\d"), tx = if_else(treatment == "Burned", "B", "U")) |>
  group_by(site, pair, tx) |>
  summarize(m = mean(duff_depth_cm, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = tx, values_from = m) |>
  mutate(pct_change = 100 * (B - U) / U, pair_id = paste(site, pair, sep = "_U"))
print(duff_pairs)

p_duff_pct <- ggplot(duff_pairs, aes(x = pct_change, y = reorder(pair_id, pct_change), fill = site)) +
  geom_col() +
  geom_vline(xintercept = 0) +
  scale_fill_manual(values = site_cols) +
  theme_minimal() +
  labs(title = "Duff Depth: % Change, Burned vs. Unburned", x = "Change in mean duff depth (%)", y = "Site and unit pair", fill = "Site")
print(p_duff_pct)

## 2. Fine Woody Debris Stacked Bar Plot ----

## by site
fwd_long <- master_df |> 
  select(site, treatment, Mg_ha_1hr, Mg_ha_10hr, Mg_ha_100hr) |>
  pivot_longer(cols = starts_with("Mg_ha_"), names_to = "fuel_class", values_to = "Mg_ha") |>
  mutate(fuel_class = factor(fuel_class, levels = c("Mg_ha_1hr", "Mg_ha_10hr", "Mg_ha_100hr"), labels = c("1 hr", "10 hr", "100 hr"))) |> 
  group_by(site, treatment, fuel_class) |>
  summarize(mean_Mg_ha = mean(Mg_ha, na.rm = TRUE), se_Mg_ha = sd(Mg_ha, na.rm = TRUE) / sqrt(n())) |>
  ungroup()

p_fwd <- ggplot(fwd_long, aes(x = treatment, y = mean_Mg_ha, fill = fuel_class)) +
  geom_col(position = "stack", width = 0.6) +
  facet_wrap(~ site, nrow = 1) +
  scale_fill_brewer(palette = "YlOrRd") +
  theme_minimal() +
  labs(title = "Fine Woody Debris (FWD) Loading", y = "Fuel Load (Mg/ha)", x = NULL, fill = "Class")
print(p_fwd)

## by unit
fwd_long <- master_df |> 
  select(site, site_unit, treatment, Mg_ha_1hr, Mg_ha_10hr, Mg_ha_100hr) |>
  pivot_longer(cols = starts_with("Mg_ha_"), names_to = "fuel_class", values_to = "Mg_ha") |>
  mutate(fuel_class = factor(fuel_class, levels = c("Mg_ha_1hr", "Mg_ha_10hr", "Mg_ha_100hr"), labels = c("1 hr", "10 hr", "100 hr"))) |> 
  group_by(site, treatment, site_unit, fuel_class) |>
  summarize(mean_Mg_ha = mean(Mg_ha, na.rm = TRUE)) |>
  ungroup()

p_fwd_unit <- ggplot(fwd_long, aes(x = treatment, y = mean_Mg_ha, fill = fuel_class)) +
  geom_col(position = "stack", width = 0.6) +
  facet_wrap(~ site_unit, nrow = 1) +
  scale_fill_brewer(palette = "YlOrRd") +
  theme_minimal() +
  labs(title = "Fine Woody Debris (FWD) Loading", y = "Fuel Load (Mg/ha)", x = NULL, fill = "Class")
print(p_fwd_unit)

## Anomaly Plots for FWD ----
fwd_anomaly <- master_df |> 
  group_by(site, treatment) |> 
  summarize(
    `1-hr`   = mean(Mg_ha_1hr, na.rm = TRUE),
    `10-hr`  = mean(Mg_ha_10hr, na.rm = TRUE),
    `100-hr` = mean(Mg_ha_100hr, na.rm = TRUE),
    .groups  = "drop"
  ) |> 
  pivot_longer(cols = c(`1-hr`, `10-hr`, `100-hr`), names_to = "fuel_class", values_to = "load") |> 
  pivot_wider(names_from = treatment, values_from = load) |> 
  mutate(delta_Mg_ha = Burned - Unburned)

# Diverging Anomaly Bar Chart
p_fwd_anomaly <- ggplot(fwd_anomaly, aes(x = site, y = delta_Mg_ha, fill = fuel_class)) +
  geom_col(position = "dodge", width = 0.7, color = "black", linewidth = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  scale_fill_brewer(palette = "Set2") +
  theme_minimal() +
  labs(
    title = "Fine Woody Debris (FWD) Net Loading Anomaly",
    subtitle = "Positive values indicates post-fire canopy inputs (scorch); negative indicates consumption",
    y = "Net Change (Burned - Unburned, Mg/ha)",
    x = NULL,
    fill = "Fuel Class"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    legend.position = "top"
  )

print(p_fwd_anomaly)

## Coarse Woody Debris Sound vs Rotten ----
cwd_long <- master_df |> select(site, treatment, Mg_ha_CWD_sound, Mg_ha_CWD_rotten) |> 
  pivot_longer(cols = starts_with("Mg_ha_CWD_"), names_to = "cwd_type", values_to = "Mg_ha") |> 
  mutate(cwd_type = ifelse(cwd_type == "Mg_ha_CWD_sound", "Sound CWD", "Rotten CWD")) |> 
  group_by(site, treatment, cwd_type) |> 
  summarize(mean_Mg_ha = mean(Mg_ha, na.rm = TRUE), .groups = "drop")

p_cwd <- ggplot(cwd_long, aes(x = treatment, y = mean_Mg_ha, fill = cwd_type)) +
  geom_col(position = "stack", width = 0.6) +
  facet_wrap(~ site, nrow = 1) +
  scale_fill_manual(values = c("Sound CWD" = "#8C510A", "Rotten CWD" = "#D8B365")) +
  theme_minimal() +
  labs(title = "Coarse Woody Debris (CWD) Loading", y = "Fuel Load (Mg/ha)", x = NULL, fill = "Type")
print(p_cwd)

## by unit
cwd_long_unit <- master_df |> select(site, site_unit, treatment, Mg_ha_CWD_sound, Mg_ha_CWD_rotten) |> 
  pivot_longer(cols = starts_with("Mg_ha_CWD_"), names_to = "cwd_type", values_to = "Mg_ha") |> 
  mutate(cwd_type = ifelse(cwd_type == "Mg_ha_CWD_sound", "Sound CWD", "Rotten CWD")) |> 
  group_by(site, treatment, site_unit, cwd_type) |> 
  summarize(mean_Mg_ha = mean(Mg_ha, na.rm = TRUE), .groups = "drop")

p_cwd_unit <- ggplot(cwd_long_unit, aes(x = treatment, y = mean_Mg_ha, fill = cwd_type)) +
  geom_col(position = "stack", width = 0.6) +
  facet_wrap(~ site_unit, nrow = 1) +
  scale_fill_manual(values = c("Sound CWD" = "#8C510A", "Rotten CWD" = "#D8B365")) +
  theme_minimal() +
  labs(title = "Coarse Woody Debris (CWD) Loading", y = "Fuel Load (Mg/ha)", x = NULL, fill = "Type")
print(p_cwd_unit)

# 3. GROUND COVER ----
ground_vars <- c("native_forbs", "native_grasses", "ferns", "woody_mesic", "woody_pyrophytic", "woody_conifer", "invasive", "bare_soil", "live_tree", "moss_lichen", "leaf_litter", "rock", "not_identifiable")

ground_df <- master_df |> 
  select(site, treatment, native_forbs, native_grasses, ferns, woody_mesic, woody_pyrophytic, woody_conifer, invasive, bare_soil, live_tree, moss_lichen, leaf_litter, rock, not_identifiable) |> 
  pivot_longer(cols = -c(site, treatment), names_to = "raw_var", values_to = "pct_cover") |> 
  mutate(category = case_when(
    raw_var == "bare_soil"~"Exposed Mineral Soil",
    raw_var %in% "leaf_litter" ~"Leaf Litter",
    raw_var %in% c("native_forbs", "native_grasses", "ferns", "moss_lichen")~"Herbaceous Cover",
    raw_var %in% c("woody_conifer", "woody_pyrophytic") ~"Pyrophytic Regeneration",
    raw_var == "woody_mesic"~"Mesophytic Regeneration",
    raw_var == "invasive"~"Invasive Species",
    TRUE~"Other"
  ))

# site means & anomaly space
ground_anomaly <- ground_df |> 
  group_by(site, treatment, category) |> 
  summarize(mean_pct = mean(pct_cover, na.rm = TRUE), .groups = "drop") |> 
  pivot_wider(names_from = treatment, values_from = mean_pct) |> 
  mutate(delta_pct = Burned - Unburned)

p_ground_anomaly <- ggplot(ground_anomaly, aes(x = site, y = delta_pct, fill = category)) +
  geom_col(position = "stack", width = 0.7, color = "black", linewidth = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  scale_fill_brewer(palette = "Set3") +
  theme_minimal() +
  labs(
    title = "Ground Cover Shift by Ecological Guild (Post-Fire Anomaly)",
    subtitle = "Highlights pyrophytic sprout response and mineral seedbed creation vs. mesic competition",
    y = "Net Change in Cover (Burned - Unburned, %)",
    x = NULL,
    fill = "Ecological Guild"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 13),
    legend.position = "top",
    legend.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )
print(p_ground_anomaly)

# 4. AREA 5: TREE ----
tree_vars <- c("mid_pyro", "mid_mesic", "mid_conifer", "mid_total", "over_pyro", "over_mesic","over_conifer", "over_total")
canopy_vars <- c("Le", "L", "LX", "LXG1", "LXG2", "DIFN", "MTA.ell", "x")

## Canopy Openness
difn_df <- master_df |> 
  group_by(site, treatment) |> 
  summarize(mean_difn = mean(DIFN, na.rm = TRUE), .groups = "drop") |> 
  pivot_wider(names_from = treatment, values_from = mean_difn) |> 
  mutate(delta_difn = Burned - Unburned)

p_difn <- ggplot(difn_df, aes(x = site, y = delta_difn, fill = delta_difn > 0)) +
  geom_col(width = 0.55, color = "black", linewidth = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray30", linewidth = 0.8) +
  scale_fill_manual(values = c("TRUE" = "#E6AB02", "FALSE" = "#7570B3"), guide = "none") +
  theme_minimal() +
  labs(
    title = "A. Canopy Openness Anomaly (DIFN)",
    y = "Net Shift (Burned - Unburned)",
    x = NULL
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    axis.text.x = element_blank(), # Hidden to align with lower plot
    panel.grid.minor = element_blank()
  )
print(p_difn)

## Midstory and Overstory guild composition
tree_long <- master_df |> 
  select(site, treatment, mid_pyro, mid_mesic, mid_conifer, 
         over_pyro, over_mesic, over_conifer) |> 
  pivot_longer(cols = -c(site, treatment), names_to = "raw_var", values_to = "val") |> 
  mutate(
    strata = ifelse(grepl("^mid_", raw_var), "Midstory", "Overstory"),
    guild  = case_when(
      grepl("pyro$", raw_var)  ~ "Pyrophytic",
      grepl("mesic$", raw_var) ~ "Mesic",
      grepl("conifer$", raw_var) ~ "Conifer"
    ),
    guild = factor(guild, levels = c("Pyrophytic", "Mesic", "Conifer"))
  ) |> 
  group_by(site, treatment, strata, guild) |> 
  summarize(mean_val = mean(val, na.rm = TRUE), .groups = "drop")

p_structure <- ggplot(tree_long, aes(x = treatment, y = mean_val, fill = guild)) +
  geom_col(position = "stack", width = 0.65, color = "black", linewidth = 0.3) +
  facet_grid(strata ~ site, scales = "free_y") +
  scale_fill_manual(values = c(
    "Pyrophytic" = "#D95F02", # Fire-adapted oak/hickory
    "Mesic"      = "#7570B3", # Fire-sensitive mesics (maple/beech)
    "Conifer"    = "#1B9E77"  # Pine/hemlock
  )) +
  theme_minimal() +
  labs(
    title = "B. Stand Structure by Strata & Functional Guild",
    y = "Density / Basal Area",
    x = NULL,
    fill = "Guild"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 12),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )

