#' @title Ch1 Site Summary Tables

# 0. SETUP AND CONFIGURATION ----
library(tidyverse)
library(here)
library(knitr)
library(gt)


# Load master dataset
master_raw <- read_csv(here("02_Data/processed/ch1_vars_master.csv"))

# 1. Calculate Summary Statistics ----
# Parse site code and treatment status
# Calculate ecological indices of interest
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

        # WOODY VEGETATION STRUCTURE ----
        ## Overstory
        over_pyro_ratio = ifelse(over_total > 0, over_pyro/(over_total), 0),
        over_mesic_ratio = ifelse(over_total > 0, over_mesic/(over_total), 0),

        ## Midstory
        mid_pyro_ratio = ifelse(mid_total > 0, mid_pyro/mid_total, 0),
        mid_mesic_ratio = ifelse(mid_total > 0, mid_mesic/mid_total, 0),

        ## Ground Cover Regeneration
        woody_regen_total = woody_mesic + woody_pyrophytic,
        ground_pyro_ratio = ifelse(woody_pyrophytic + woody_mesic > 0, woody_pyrophytic/woody_regen_total, 0),
        ground_mesic_ratio = ifelse(woody_pyrophytic + woody_mesic > 0, woody_mesic/woody_regen_total, 0),

        # Mesophication Shift Indices ----
        ## Canopy recruitment
        msi_over_to_mid = mid_mesic_ratio - over_mesic_ratio,

        ## Midstory recruitment
        msi_mid_to_ground = ground_mesic_ratio - mid_mesic_ratio,

        # Mesic regeneration
        msi_over_to_ground = ground_mesic_ratio - over_mesic_ratio,

        # Multi-Strata Index; combines canopy to mid and canopy to ground. positive values denote a mesic shift, negative denote a pyrophytic recovery, 0 is equilibrium
        cmsi = 0.5 * msi_over_to_mid + 0.5 * msi_over_to_ground,

        # FUELS ----
        ## CWD rotten proportion
        cwd_rotten_ratio = ifelse(Mg_ha_CWD_total > 0, Mg_ha_CWD_rotten/Mg_ha_CWD_total, 0),

        # GROUND COVER ----
        veg_total = native_forbs + native_grasses + ferns + moss_lichen + woody_pyrophytic + woody_mesic + invasive,
        herb_total = native_forbs + native_grasses + ferns + invasive

    )

# 2. Generate Site Metadata Lookup Table ----
# Site metadata lookup table (manager, time since burn, burn unit size, etc.)
    site_metadata <- tribble(
        ~Site_Code, ~Full_Name, ~Manager, ~Last_Burn_Year, ~Burn_Unit_Size_ha, ~Unit_Notes,
        "DANS", "Dans Mountain Wildlife Management Area", "MD DNR", "2025", 60, "One of 3 burn units at site",
        "FINZ", "Finzel Swamp Preserve", "TNC", "2024", 4.8, "Frost Pocket Wetland Buffer",
        "FTHI", "Fort Hill Preserve", "TNC", "2024", 0.8, "micro-unit; active invasion vector",
        "SHCP", "Sideling Hill Creek Preserve", "TNC", "2019 / 2022", 20.4, "Unit B1 (4.0 ha, 2022) & Unit B2 (16.4 ha, 2019)",
        "WARR", "Warrior Mountain Wildlife Management Aera", "MD DNR", "2024", 120, "Largest burn unit"
    )

# 3. Wrangle Data into Summary Tables ----
unit_summary_tbl <- master_df |> 
  group_by(Site_Code, Unit) |> 
  summarise(
    n_plots          = n(),
    # TOPOGRAPHY AND EDAPHICS
    mean_twi         = mean(twi, na.rm = TRUE),
    mean_OM          = mean(OM_pct, na.rm = TRUE),
    mean_pH          = mean(pH, na.rm = TRUE),
    mean_CEC         = mean(CEC_meq_100g, na.rm = TRUE),
    mean_BaseSat     = mean(Base_Sat_Pct, na.rm = TRUE),

    # LIGHT AND WOODY VEG STRUCTURE
    mean_DIFN        = mean(DIFN, na.rm = TRUE),
    mean_cmsi        = mean(cmsi, na.rm = TRUE),
    over_mesic_pct   = mean(over_mesic_ratio, na.rm = TRUE) * 100,
    mid_mesic_pct    = mean(mid_mesic_ratio, na.rm = TRUE) * 100,

    # FUELS
    mean_duff        = mean(duff_depth_cm, na.rm = TRUE),
    mean_FWD         = mean(Mg_ha_FWD_total, na.rm = TRUE),
    mean_CWD         = mean(Mg_ha_CWD_total, na.rm = TRUE),
    cwd_rotten_pct   = mean(cwd_rotten_ratio, na.rm = TRUE) * 100,

    # GROUND COVER
    mean_bare_soil   = mean(bare_soil, na.rm = TRUE) * 100,
    ground_pyro_pct  = mean(woody_pyrophytic, na.rm = TRUE) * 100,
    mean_native_herb = mean(herb_total, na.rm = TRUE) * 100,
    mean_veg         = mean(veg_total, na.rm = TRUE) * 100,
    mean_invasive    = mean(invasive, na.rm = TRUE) * 100,
    .groups = "drop"
  ) |> 
  left_join(site_metadata, by = "Site_Code")

# 4. Table Generation Function ----
generate_site_table <- function(target_site) {
  
  # Extract site-specific metadata for table title
  meta_sub <- site_metadata |> filter(Site_Code == target_site)
  site_title <- paste0(meta_sub$Full_Name, " (Last Burn: ", meta_sub$Last_Burn_Year, ", Size: ", meta_sub$Burn_Unit_Size_ha, " ha)")

  unit_summary_tbl |> 
    filter(Site_Code == target_site) |> 
    select(
      Unit, n_plots,
      mean_twi, mean_pH, mean_OM, mean_BaseSat,
      mean_DIFN, mean_cmsi, over_mesic_pct, mid_mesic_pct,
      mean_duff, mean_FWD, mean_CWD, cwd_rotten_pct,
      mean_bare_soil, ground_pyro_pct, mean_native_herb, mean_invasive
    ) |> 
    gt() |> 
    tab_header(
      title = site_title
    ) |> 
    tab_spanner(label = "Topography & Soils", columns = c(mean_twi, mean_pH, mean_OM, mean_BaseSat)) |> 
    tab_spanner(label = "Structure & Light", columns = c(mean_DIFN, mean_cmsi, over_mesic_pct, mid_mesic_pct)) |> 
    tab_spanner(label = "Fuels & Consumption", columns = c(mean_duff, mean_FWD, mean_CWD, cwd_rotten_pct)) |> 
    tab_spanner(label = "Ground Layer Response (%)", columns = c(mean_bare_soil, ground_pyro_pct, mean_native_herb, mean_invasive)) |> 
    cols_label(
      Unit              = "Unit",
      n_plots           = "Plots",
      mean_twi          = "TWI",
      mean_pH           = "pH",
      mean_OM           = "OM (%)",
      mean_BaseSat      = "Base Sat (%)",
      mean_DIFN         = "Canopy Open (%)",
      mean_cmsi         = "CMSI Index",
      over_mesic_pct    = "Over Mesic (%)",
      mid_mesic_pct     = "Mid Mesic (%)",
      mean_duff         = "Duff (cm)",
      mean_FWD          = "FWD (Mg/ha)",
      mean_CWD          = "CWD (Mg/ha)",
      cwd_rotten_pct    = "Rotten CWD (%)",
      mean_bare_soil    = "Bare Soil",
      ground_pyro_pct   = "Pyro Woody",
      mean_native_herb  = "Native Herb",
      mean_invasive     = "Invasive"
    ) |> 
    fmt_number(
      columns = c(mean_twi, mean_pH, mean_OM, mean_BaseSat, mean_DIFN, over_mesic_pct, mid_mesic_pct, mean_duff, mean_FWD, mean_CWD, cwd_rotten_pct, mean_bare_soil, ground_pyro_pct, mean_native_herb, mean_invasive),
      decimals = 1
    ) |> 
    fmt_number(columns = mean_cmsi, decimals = 3) |> 
    tab_options(
      table.width = pct(100),
      heading.title.font.weight = "bold",
      column_labels.font.weight = "bold"
    )
}

# 5. Generate Tables for Each Site ----
site_codes <- unique(unit_summary_tbl$Site_Code)
site_tables <- lapply(site_codes, generate_site_table)