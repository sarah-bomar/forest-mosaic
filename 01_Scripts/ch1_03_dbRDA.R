#' @title Global and Site-Specific dbRDA CH1

# 0. SETUP AND CONFIGURATION ----
library(tidyverse)
library(here)
library(vegan)
library(car)
library(patchwork)

master_raw <- read_csv(here("02_Data/processed/ch1_vars_master.csv"))

# 1. Data Wrangling ----
master_df <- master_raw |> 
    mutate(
        # Make OM% a numeric column (convert all "12+%" to 12 for the sake of analysis) and flag for future reference
        OM_pct = as.numeric(str_replace(as.character(OM_pct), "\\+", "")),
        OM_capped = str_detect(as.character(OM_pct), "\\+"),
        
        # Extract site and unit codes
        Site_Code = str_extract(Plot_ID, "^[A-Z]+"),
        Unit = case_when(
      str_detect(Plot_ID, "_B1") ~ "Burn",
      str_detect(Plot_ID, "_B2") ~ "Burn2",
      str_detect(Plot_ID, "_U1") ~ "Control",
      str_detect(Plot_ID, "_U2") ~ "Control2",
      str_detect(Plot_ID, "_BG_") ~ "Burn",
      str_detect(Plot_ID, "_UG_") ~ "Control",
      str_detect(Plot_ID, "_B") ~ "Burn",
      str_detect(Plot_ID, "_U") ~ "Control",
      TRUE ~ "Unknown"
    ),

        ## WOODY VEGETATION STRUCTURE ----
        ## Overstory
        over_pyro_ratio = ifelse(over_total > 0, over_pyro/(over_total), 0),
        over_mesic_ratio = ifelse(over_total > 0, over_mesic/(over_total), 0),

        ## Midstory
        mid_pyro_ratio = ifelse(mid_total > 0, mid_pyro/mid_total, 0),
        mid_mesic_ratio = ifelse(mid_total > 0, mid_mesic/mid_total, 0),

        ## Ground Cover Regeneration ----
        woody_regen_total = woody_mesic + woody_pyrophytic,
        ground_pyro_ratio = ifelse(woody_pyrophytic + woody_mesic > 0, woody_pyrophytic/woody_regen_total, 0),
        ground_mesic_ratio = ifelse(woody_pyrophytic + woody_mesic > 0, woody_mesic/woody_regen_total, 0),

        ## Mesophication Shift Indices ----
        ## Canopy recruitment
        msi_over_to_mid = mid_mesic_ratio - over_mesic_ratio,

        ## Midstory recruitment
        msi_mid_to_ground = ground_mesic_ratio - mid_mesic_ratio,

        ## Mesic regeneration
        msi_over_to_ground = ground_mesic_ratio - over_mesic_ratio,

        # Multi-Strata Index; combines canopy to mid and canopy to ground. positive values denote a mesic shift, negative denote a pyrophytic recovery, 0 is equilibrium
        cmsi = 0.5 * msi_over_to_mid + 0.5 * msi_over_to_ground,

        ## FUELS ----
        ## CWD rotten proportion
        cwd_rotten_ratio = ifelse(Mg_ha_CWD_total > 0, Mg_ha_CWD_rotten/Mg_ha_CWD_total, 0),

        ## GROUND COVER ----
        veg_total = native_forbs + native_grasses + ferns + moss_lichen + woody_pyrophytic + woody_mesic + invasive,
        herb_total = native_forbs + native_grasses + ferns + invasive
  )


# 1. Correlation Matrix ----
abiotic_vars <- master_df |> 
  select(
    # topography
    elev, slope, aspect, northness, eastness, beers_aspect, tpi, twi,
    # Canopy
    Le, L, LX, LXG1, LXG2, DIFN, MTA.ell, x,
    # Fuels
    Mg_ha_1hr, Mg_ha_10hr, Mg_ha_100hr, Mg_ha_FWD_total, Mg_ha_CWD_rotten, Mg_ha_CWD_sound, Mg_ha_CWD_total, Mg_ha_woody_total, duff_depth_cm, fuel_height_cm,
    # Soils
    pH, P_Index, K_Index, Mg_Index, Ca_Index, B_kg_ha, Mn_kg_ha, Zn_kg_ha, `SO4-S_kg_ha`, OM_pct, CEC_meq_100g, P_sat_Pct, Base_Sat_Pct, Buffer_pH,
    # Trees
    over_total, over_pyro, over_mesic, over_conifer, mid_total, mid_pyro, mid_mesic, mid_conifer
  ) |> 
    # remove na rows
    drop_na()

corr_matrix <- abiotic_vars |> 
    # check for collinearity
    cor() |>
    # convert to a data frame and pivot longer to make things easier to see
    as.data.frame() |>
    rownames_to_column(var = "Variable") |>
    pivot_longer(cols = -Variable, names_to = "Variable2", values_to = "Correlation") |>
    # filter for high correlations
    filter(abs(Correlation) >= 0.7 & Variable != Variable2) |>
    arrange(desc(abs(Correlation)))

  print(corr_matrix)

# 2. Global dbRDA ----
rda_data <- master_df |> 
  select(
Plot_ID, Site_Code, Unit,
    # topography
    elev, slope, beers_aspect, tpi, twi,
    # Light/Structure
    DIFN,
    # Soil Chemistry
    pH,
    # Organic Matter
    duff_depth_cm,
    # Fuels
    Mg_ha_woody_total,
    #Trees
    over_mesic_ratio, mid_mesic_ratio,
    # Response variables (biotic community)
    native_forbs, native_grasses, ferns, moss_lichen, woody_pyrophytic, woody_mesic, invasive
  ) |> 
  drop_na() |> 
  # filter out any rows with 0 vegetative ground cover
mutate(total_veg = native_forbs + native_grasses + ferns + moss_lichen + woody_pyrophytic + woody_mesic + invasive) |> 
  filter(total_veg > 0)

veg_matrix <- rda_data |> 
  select(native_forbs, native_grasses, ferns, woody_mesic,moss_lichen, woody_pyrophytic, invasive) |> 
  as.matrix()

env_screened <- rda_data |> 
  select(elev, slope, beers_aspect, tpi, twi, DIFN, pH, duff_depth_cm, Mg_ha_woody_total, over_mesic_ratio, mid_mesic_ratio)

# Verify Variance inflation factor
vif_check <- car::vif(lm(native_forbs ~ elev + slope + beers_aspect + tpi + twi + DIFN + pH + duff_depth_cm + Mg_ha_woody_total + over_mesic_ratio + mid_mesic_ratio, data = master_df))
print(vif_check)

# fit null and db-RDA models with Bray-Curtis distance
null_mod <- capscale(veg_matrix ~ 1, data = env_screened, dist = "bray")
full_mod <- capscale(veg_matrix ~ elev + slope + beers_aspect + tpi + twi + DIFN + pH + duff_depth_cm + Mg_ha_woody_total + over_mesic_ratio + mid_mesic_ratio, data = env_screened, dist = "bray")


# Stepwise model selection based on adj R2
set.seed(42)
selected_mod <- ordiR2step(null_mod, scope = formula(full_mod), direction = "both")

summary(selected_mod)
anova(selected_mod, by = "term")

## Plot: Global dbRDA ----
# 1. Fit the final selected model
final_rda <- capscale(veg_matrix ~ tpi + over_mesic_ratio + elev + duff_depth_cm + pH, data = env_screened, dist = "bray")

# 2. Extract Site Coordinates (The dots)
site_scores <- as.data.frame(scores(final_rda, display = "sites"))
site_scores$Site_Code <- rda_data$Site_Code
site_scores$Unit <- rda_data$Unit

# 3. Extract Environmental Vectors (The arrows)
env_scores <- as.data.frame(scores(final_rda, display = "bp"))
env_scores$Variable <- rownames(env_scores)

# Clean up variable names for poster readability
env_scores$Variable <- dplyr::recode(env_scores$Variable,
                              "tpi" = "Topographic Position",
                              "over_mesic_ratio" = "Mesic Overstory Ratio",
                              "elev" = "Elevation",
                              "duff_depth_cm" = "Duff Depth",
                              "pH" = "Soil pH")


# We use a multiplier (e.g., * 1.5) on the vectors to scale them visually past the center cluster
arrow_scale <- 4

ggplot() +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray80") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray80") +
  geom_point(data = site_scores, aes(x = CAP1, y = CAP2, color = Site_Code, shape = Unit), size = 3, alpha = 0.8) +
  geom_segment(data = env_scores, aes(x = 0, y = 0, xend = CAP1 * arrow_scale, yend = CAP2 * arrow_scale), arrow = arrow(length = unit(0.2, "cm")), color = "black", size = 1) +
  geom_text(data = env_scores, aes(x = CAP1 * arrow_scale, y = CAP2 * arrow_scale, label = Variable), fontface = "bold", size = 5,) +
  scale_color_viridis_d(option = "turbo", name = "Site") +
  labs(title = "Ground Cover Assembly Driven by Topography & Legacy Overstory",
       x = paste0("CAP1 (", round(final_rda$CCA$eig[1] / final_rda$tot.chi * 100, 1), "%)"),
       y = paste0("CAP2 (", round(final_rda$CCA$eig[2] / final_rda$tot.chi * 100, 1), "%)"),
       shape = "Treatment") +
  theme_classic(base_size = 14) +
  theme(legend.position = "right",
        panel.border = element_rect(color = "black", fill = NA, size = 1),
        plot.title = element_text(face = "bold"))

# Site-specific dbRDA ----
# 1. Prepare master data and clean variables
# Get list of unique sites
site_list <- unique(rda_data$Site_Code)

# Container list to store site plot objects
site_plots <- list()
site_models <- list()

env_cols <- c(
  "elev", "slope", "beers_aspect", "tpi", "twi", "DIFN", "pH", "duff_depth_cm", "Mg_ha_woody_total", "over_mesic_ratio", "mid_mesic_ratio"
)

# Variable label lookup table for clean poster text
var_labels <- c(
  "elev" = "Elevation",
  "slope" = "Slope",
  "beers_aspect" = "Beers Aspect",
  "tpi" = "Topographic Position",
  "twi" = "Topographic Wetness Index",
  "DIFN" = "Canopy Open (%)",
  "pH" = "Soil pH",
  "duff_depth_cm" = "Duff Depth (cm)",
  "Mg_ha_woody_total" = "Woody Fuel Load (Mg/ha)",
  "over_mesic_ratio" = "Mesic Overstory Ratio",
  "mid_mesic_ratio" = "Mesic Midstory Ratio"
)

sites <- unique(rda_data$Site_Code)

site_plots <- map(sites, function(current_site) {
  
  # 1. Subset data and strictly filter NAs and zero-cover plots FOR THIS SITE
  sub_data <- rda_data |> 
    filter(Site_Code == current_site) |> 
    drop_na(all_of(c(env_cols, "native_forbs", "native_grasses", "ferns", "woody_mesic", "woody_pyrophytic", "invasive"))) |> 
    mutate(total_veg = native_forbs + native_grasses + ferns + woody_mesic + woody_pyrophytic + invasive) |> 
    filter(total_veg > 0)
  
  # 2. Build matrices
  veg_mat <- sub_data |> 
    select(native_forbs, native_grasses, ferns, woody_mesic, woody_pyrophytic, invasive) |> 
    as.matrix()
  
  env_mat <- sub_data |> 
    select(all_of(env_cols)) |> 
    as.data.frame()
  
  # Drop any environmental columns that have zero variance within this specific site
  env_mat <- env_mat[, sapply(env_mat, function(x) var(x, na.rm = TRUE) > 0), drop = FALSE]
  
  # 3. Model selection via ordiR2step
  null_mod <- capscale(veg_mat ~ 1, data = env_mat, dist = "bray")
  full_mod <- capscale(veg_mat ~ ., data = env_mat, dist = "bray")
  
  set.seed(123)
  sel_mod <- tryCatch({
    ordiR2step(null_mod, scope = formula(full_mod), R2permutations = 999, trace = FALSE)
  }, error = function(e) {
    return(null_mod) # Fallback to null model if selection fails
  })
  
  selected_terms <- attr(terms(sel_mod), "term.labels")
  
  # 4. Extract site scores dynamically (handles both CAP1/CAP2 and MDS1/MDS2 seamlessly)
  site_scores <- as.data.frame(scores(sel_mod, display = "sites"))
  colnames(site_scores)[1:2] <- c("Dim1", "Dim2") # Rename axes uniformly to Dim1 and Dim2
  site_scores$Unit <- sub_data$Unit
  
  # Variance explained calculation
  tot_var <- sel_mod$tot.chi
  if (length(selected_terms) > 0) {
    dim1_var <- round(sel_mod$CCA$eig[1] / tot_var * 100, 1)
    dim2_var <- round(sel_mod$CCA$eig[2] / tot_var * 100, 1)
    xlab_str <- paste0("CAP1 (", dim1_var, "%)")
    ylab_str <- paste0("CAP2 (", dim2_var, "%)")
  } else {
    dim1_var <- round(sel_mod$CA$eig[1] / tot_var * 100, 1)
    dim2_var <- round(sel_mod$CA$eig[2] / tot_var * 100, 1)
    xlab_str <- paste0("MDS1 (", dim1_var, "%)")
    ylab_str <- paste0("MDS2 (", dim2_var, "%)")
  }
  
  # 5. Build base plot
  p <- ggplot() +
    geom_vline(xintercept = 0, linetype = "dashed", color = "gray80") +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray80") +
    geom_point(data = site_scores, aes(x = Dim1, y = Dim2, shape = Unit), 
               color = "darkslategrey", size = 3, alpha = 0.85) +
    labs(title = paste0("Site: ", current_site),
         x = xlab_str, y = ylab_str, shape = "Treatment") +
    theme_classic(base_size = 12) +
    theme(panel.border = element_rect(color = "black", fill = NA, size = 0.8),
          plot.title = element_text(face = "bold", size = 14))
  
  # 6. Add arrows if variables were selected
  if (length(selected_terms) > 0) {
    env_scores <- as.data.frame(scores(sel_mod, display = "bp"))
    colnames(env_scores)[1:2] <- c("Dim1", "Dim2")
    env_scores$Variable <- rownames(env_scores)
    env_scores$Label <- dplyr::recode(env_scores$Variable, !!!var_labels)
    
    # Scale arrows relative to plot spread
    arrow_scale <- max(abs(c(site_scores$Dim1, site_scores$Dim2))) * 0.75
    
    p <- p +
      geom_segment(data = env_scores, 
                   aes(x = 0, y = 0, xend = Dim1 * arrow_scale, yend = Dim2 * arrow_scale), 
                   arrow = arrow(length = unit(0.2, "cm")), color = "firebrick", size = 1) +
      geom_text(data = env_scores, 
                      aes(x = Dim1 * arrow_scale, y = Dim2 * arrow_scale, label = Label), 
                      color = "firebrick", fontface = "bold", size = 4)
  }
  
  return(p)
})

names(site_plots) <- sites
# Combine all generated plots into a multi-panel figure
wrap_plots(site_plots, ncol = 1) + 
  plot_annotation(
    title = "Site-Specific Ground Cover Assembly Drivers",
    subtitle = "db-RDA constrained ordinations by individual study site",
    theme = theme(plot.title = element_text(face = "bold", size = 16))
  )


site_plots[["DANS"]]
site_plots[["FINZ"]]
site_plots[["FTHI"]]
site_plots[["WARR"]]
site_plots[["SHCP"]]