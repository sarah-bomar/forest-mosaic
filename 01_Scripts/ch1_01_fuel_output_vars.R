# Brown Fuel Transect Calculations
## Adjusted for eastern Oak-Hickory forests

library(tidyverse)

calculate_fuel_loading <- function(
  input_path,
  output_path = NULL,
  cwd_length_m = 10.0,
  fwd_length_m = 3.0
) {
  # 1. Load Field Data
  df <- read_csv(input_path, show_col_types = FALSE)

  # 2. Define Constants
  # Specific Gravities - Anderson 1978 Oak/Hickory
  s_1hr <- 0.70
  s_10hr <- 0.70
  s_100hr <- 0.58
  s_sound <- 0.58
  s_rotten <- 0.30

  # Quadratic Mean Diamaters (d^2) converted from in^2 to cm^2 - Woodall & Monleon 2009
  # 1 in^2 = 6.4516 cm^2
  d2_1hr_cm2 <- 0.0180 * 6.4516 # 0.1161 cm^2
  d2_10hr_cm2 <- 0.2720 * 6.4516 # 1.7548 cm^2
  d2_100hr_cm2 <- 3.1790 * 6.4516 # 20.5096 cm^2

  # Non-Horizontal Angle Correction Factors - Same as Brown 1974
  a_fwd <- 1.13
  a_cwd <- 1.00

  # Transect Lengths (meters)
  L_fwd <- fwd_length_m #3 meters
  L_cwd <- cwd_length_m #10 meters

  # Formula Constant (pi^2/8) & Conversion Factor
  k_metric <- (pi^2) / 8 # ~1.2337
  mgha_to_tons_ac <- 0.4460917 # 1 Mg/ha = 0.4460917 tons/acre

  # 3. Calculate Fuel Loadings
  results <- df |>
    mutate(
      #Slope Correction Factor: c = sqrt(1 + % slope / 100)^2)
      c_slope = sqrt(1 + (Slope / 100)^2),

      # --- Fine Woody Debris (Mg/ha) ---
      Mg_ha_1hr = (k_metric *
        count_1hr *
        d2_1hr_cm2 *
        s_1hr *
        a_fwd *
        c_slope) /
        L_fwd,
      Mg_ha_10hr = (k_metric *
        count_10hr *
        d2_10hr_cm2 *
        s_10hr *
        a_fwd *
        c_slope) /
        L_fwd,
      Mg_ha_100hr = (k_metric *
        count_100hr *
        d2_100hr_cm2 *
        s_100hr *
        a_fwd *
        c_slope) /
        L_fwd,
      Mg_ha_FWD_total = Mg_ha_1hr + Mg_ha_10hr + Mg_ha_100hr,

      # --- Coarse Woody Debris (Mg/ha) ---
      # Sum of squared diameters (cm^2) for sound and rotten pieces
      sum_d2_sound = rowSums(
        pick(sound1, sound2, sound3, sound4)^2,
        na.rm = TRUE
      ),
      sum_d2_rotten = rowSums(pick(rotten1, rotten2, rotten3)^2, na.rm = TRUE),

      Mg_ha_CWD_sound = (k_metric * sum_d2_sound * s_sound * a_cwd * c_slope) /
        L_cwd,
      Mg_ha_CWD_rotten = (k_metric *
        sum_d2_rotten *
        s_rotten *
        a_cwd *
        c_slope) /
        L_cwd,
      Mg_ha_CWD_total = Mg_ha_CWD_sound + Mg_ha_CWD_rotten,

      # --- Total Woody Fuel Loading (Mg/ha) ---
      Mg_ha_woody_total = Mg_ha_FWD_total + Mg_ha_CWD_total,

      # --- Duff Depth & Fuel Bed Height Averages (cm) ---
      duff_depth_cm = rowMeans(pick(duff1, duff2), na.rm = TRUE),
      fuel_height_cm = rowMeans(pick(fuel1, fuel2, fuel3), na.rm = TRUE)
    )
  # Export CSV if requested
  if (!is.null(output_path)) {
    write_csv(results, output_path)
    cat("Results successfully exported to:", output_path, "\n")
  }

  return(results)
}

# Run Calculation ----
fuel_data <- calculate_fuel_loading(
  input_path = "02_Data/raw/ch1_2026_field_collection.csv",
  cwd_length_m = 10.0,
  fwd_length_m = 3.0
)

# Format and Export CSV ----
fuel_data <- fuel_data |>
  select(
    Plot_ID,
    Mg_ha_1hr,
    Mg_ha_10hr,
    Mg_ha_100hr,
    Mg_ha_FWD_total,
    Mg_ha_CWD_sound,
    Mg_ha_CWD_rotten,
    Mg_ha_CWD_total,
    Mg_ha_woody_total,
    duff_depth_cm,
    fuel_height_cm
  )
write.csv(
  fuel_data,
  "02_Data/processed/ch1_vars_fuels.csv",
  na = "", row.names = FALSE
)
