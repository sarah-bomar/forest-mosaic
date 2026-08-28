# Brown Transect Functions
# Data Structure
# Columns: Season, Site, Treatment, Subsite, Transect, Quadrat, count_1hr, count_10hr, count_100hr, sound1, sound2, rotten1, rotten2, rotten3, duff1, dufff2, fuel1, fuel2, fuel3


# Libraries ----
library(tidyverse)

# Functions ----
## Transect Level ----
# 1 hr, 10hr, 100 hr summary table function at transect level
brown_tpa_1hr_100hr <- function(data, site, subsite, transect,
                                # Default values for the parameters
                                quadrat = c(1,2,3,4,5,6),
                                samp_plane_1hr = 2,
                                samp_plane_10hr = 2,
                                samp_plane_100hr = 3,
                                samp_plane_full = 10,
                                sampling_points = 6,
                                ad2_1hr = 0.0151,
                                ad2_10hr = 0.289,
                                ad2_100hr = 2.76,
                                sg_1hr = 0.48,
                                sg_10hr = 0.48,
                                sg_100hr = 0.4) {
  # Check if the data frame has the required columns
  required_columns <- c("Site", "Subsite", "Transect", "Slope", "Quadrat", "count_1hr", "count_10hr", "count_100hr")
  
  missing_columns <- setdiff(required_columns, colnames(data))
  if (length(missing_columns) > 0) {
    stop(paste("Missing columns in data:", paste(missing_columns, collapse = ", ")))
  }
  # Filter the data based on the season, site, and transect
  filtered_data <- data[data$Site == site & data$Subsite == subsite & data$Transect %in% transect & data$Quadrat %in% quadrat, ]
  if (nrow(filtered_data) == 0) {
    stop("No data found for the specified season, site, subsite, and transect.")
  }
  
  # Brown Calculations
  ## Slope Correction (c)
  c <- mean(filtered_data$Slope)
  if (is.na(c)) {
    c <- 1
  } else {
    c <- round(sqrt(1+(c/100)^2), 2)
  }
  
  ## Nonhorizontal angle correction (a)
  a_03 <- 1.13
  
  ## Length of Sampling Line (ft)
  L_1hr <- round(samp_plane_1hr*sampling_points*3.28, 2)
  L_10hr <- round(samp_plane_10hr*sampling_points*3.28, 2)
  L_100hr <- round(samp_plane_100hr*sampling_points*3.28, 2)
  
  ## Tons per Acre
  tpa_1hr <- round((11.64*sum(filtered_data$count_1hr, na.rm = TRUE) * ad2_1hr * sg_1hr * a_03 * c) / L_1hr, 2)
  tpa_10hr <- round((11.64*sum(filtered_data$count_10hr, na.rm = TRUE) * ad2_10hr * sg_10hr * a_03 * c) / L_10hr, 2)
  tpa_100hr <- round((11.64*sum(filtered_data$count_100hr, na.rm = TRUE) * ad2_100hr * sg_100hr * a_03 * c) / L_100hr, 2)
  
  # Result
  result_03 <- data.frame(
    Size_Class = c("hr1", "hr10", "hr100"),
    Constant = 11.64,
    n = c(sum(filtered_data$count_1hr, na.rm = TRUE), 
          sum(filtered_data$count_10hr, na.rm = TRUE), 
          sum(filtered_data$count_100hr, na.rm = TRUE)),
    d2 = c(ad2_1hr, ad2_10hr, ad2_100hr),
    s = c(sg_1hr, sg_10hr, sg_100hr),
    a = a_03,
    c = c,
    NL_ft = c(L_1hr, L_10hr, L_100hr),
    NL_m = c(L_1hr/3.28, L_10hr/3.28, L_100hr/3.28),
    Tons_per_Acre = c(tpa_1hr, tpa_10hr, tpa_100hr),
    Kg_per_Ha = c(round(tpa_1hr * 2241.7, 2), round(tpa_10hr * 2241.7, 2), round(tpa_100hr * 2241.7, 2))
  )
  return(result_03)
}

# 3+" sound and rotten summary table function at transect level
brown_tpa_3plus <- function(data, site, subsite, transect,
                            # Default values for the parameters
                            quadrat = c(1,2,3,4,5,6),
                            samp_plane_full = 10,
                            sampling_points = 6,
                            sg_sound = 0.4,
                            sg_rotten = 0.3) {
  # Check if the data frame has the required columns
  required_columns <- c("Site", "Subsite", "Transect", "Slope", "Quadrat", "sound1", "sound2", "rotten1", "rotten2", "rotten3")
  
  missing_columns <- setdiff(required_columns, colnames(data))
  if (length(missing_columns) > 0) {
    stop(paste("Missing columns in data:", paste(missing_columns, collapse = ", ")))
  }
  # Filter the data based on the season, site, and transect
  filtered_data <- data[data$Site == site & data$Subsite == subsite & data$Transect %in% transect & data$Quadrat %in% quadrat, ]
  if (nrow(filtered_data) == 0) {
    stop("No data found for the specified site, subsite, and transect.")
  }
  # Brown Calculations
  ## Slope Correction (c)
  c <- mean(filtered_data$Slope)
  if (is.na(c)) {
    c <- 1
  } else {
    c <- round(sqrt(1+(c/100)^2), 2)
  }
  ## Nonhorizontal angle correction (a)
  a_3plus <- 1.00
  ## Length of Sampling Line (ft)
  L_full <- round(samp_plane_full*sampling_points*3.28, 2)
  ## Sum diameter for each 3+" sound and rotten (cm)
  sum_sound <- sum(filtered_data$sound1, filtered_data$sound2, na.rm = TRUE)
  sum_rotten <- sum(filtered_data$rotten1, filtered_data$rotten2, filtered_data$rotten3, na.rm = TRUE)
  ## Number of sound and rotten
  n_sound <- sum(!is.na(filtered_data$sound1)) + sum(!is.na(filtered_data$sound2))
  n_rotten <- sum(!is.na(filtered_data$rotten1)) + sum(!is.na(filtered_data$rotten2)) + sum(!is.na(filtered_data$rotten3))
  ## Average diameter for each 3+" sound and rotten (cm)
  ad_sound <- round(sum_sound / n_sound, 2)
  ad_rotten <- round(sum_rotten / n_rotten, 2)
  ## Sum of the squared diameters for each 3+" sound and rotten
  # square all non NA values in the sound and rotten columns and add them together (ft^2)
  ad2_sound <- round(sum((filtered_data$sound1*0.033)^2, (filtered_data$sound2*0.033)^2, na.rm = TRUE), 2)
  ad2_rotten <- round(sum((filtered_data$rotten1*0.033)^2, (filtered_data$rotten2*0.033)^2, (filtered_data$rotten3*0.033)^2, na.rm = TRUE), 2)
  
  ## Tons per Acre
  tpa_sound <- round((11.64*ad2_sound * sg_sound * a_3plus * c) / L_full, 2)
  tpa_rotten <- round((11.64*ad2_rotten * sg_rotten * a_3plus * c) / L_full, 2)
  
  ## Result
  result_3plus <- data.frame(
    Size_Class = c("S_3", "R_3"),
    Constant = 11.64,
    sum_d2 = c(ad2_sound, ad2_rotten),
    s = c(sg_sound, sg_rotten),
    a = a_3plus,
    c = c,
    NL_ft = L_full,
    NL_m = L_full/3.28,
    Tons_per_Acre = c(tpa_sound, tpa_rotten),
    Kg_per_Ha = c(round(tpa_sound * 2241.7, 2), round(tpa_rotten * 2241.7, 2)),
    sum_d_cm = c(sum_sound, sum_rotten),
    n = c(n_sound, n_rotten),
    ad_cm = c(ad_sound, ad_rotten)
  )
  return(result_3plus)
}

# Duff and Fuel summary table function
brown_duff_fuel <- function(data, site, subsite, transect,
                            # Default values for the parameters
                            quadrat = c(1,2,3,4,5,6)) {
  # Check if the data frame has the required columns
  required_columns <- c("Site", "Subsite", "Transect", "Quadrat", "duff1", "duff2", "fuel1", "fuel2", "fuel3")
  
  missing_columns <- setdiff(required_columns, colnames(data))
  if (length(missing_columns) > 0) {
    stop(paste("Missing columns in data:", paste(missing_columns, collapse = ", ")))
  }
  # Filter the data based on the season, site, and transect
  filtered_data <- data[data$Site == site & data$Subsite == subsite & data$Transect %in% transect & data$Quadrat %in% quadrat, ]
  if (nrow(filtered_data) == 0) {
    stop("No data found for the specified site, subsite, and transect.")
  }
  
  # Brown Calculations
  ## Sum Depths
  sum_duff_cm <- sum(filtered_data$duff1, filtered_data$duff2, na.rm = TRUE)
  sum_duff_in <- round(sum_duff_cm * 0.393701, 2)
  
  sum_fuel_cm <- sum(filtered_data$fuel1, filtered_data$fuel2, filtered_data$fuel3, na.rm = TRUE)
  sum_fuel_in <- round(sum_fuel_cm * 0.393701, 2)
  ## Number of duff and fuel observations
  n_duff <- length(filtered_data$duff1) + length(filtered_data$duff2)
  n_fuel <- length(filtered_data$fuel1) + length(filtered_data$fuel2) + length(filtered_data$fuel3)
  ## Average duff and fuel
  av_duff_cm <- round(mean(c(filtered_data$duff1, filtered_data$duff2), na.rm = TRUE), 2)
  av_duff_in <- round(av_duff_cm * 0.393701, 2)
  av_fuel_cm <- round(mean(c(filtered_data$fuel1, filtered_data$fuel2, filtered_data$fuel3), na.rm = TRUE), 2)
  av_fuel_in <- round(av_fuel_cm * 0.393701, 2)
  # Result
  result <- data.frame(
    Ground = c("Duff", "Fuel"),
    n = c(n_duff, n_fuel),
    sum_cm = c(sum_duff_cm, sum_fuel_cm),
    sum_in = c(sum_duff_in, sum_fuel_in),
    av_cm = c(av_duff_cm, av_fuel_cm),
    av_in = c(av_duff_in, av_fuel_in)
  )
  return(result)
}

## By site and treatment ----
# 1 hr, 10hr, 100 hr summary table function
brown_1hr_100hr_bin <- function(data, site, treatment, sampling_points,
                                # Default values for the parameters
                                samp_plane_1hr = 2,
                                samp_plane_10hr = 2,
                                samp_plane_100hr = 3,
                                samp_plane_full = 10,
                                ad2_1hr = 0.0151,
                                ad2_10hr = 0.289,
                                ad2_100hr = 2.76,
                                sg_1hr = 0.48,
                                sg_10hr = 0.48,
                                sg_100hr = 0.4) {
  # Check if the data frame has the required columns
  required_columns <- c("Site", "Treatment", "Slope", "count_1hr", "count_10hr", "count_100hr")
  
  missing_columns <- setdiff(required_columns, colnames(data))
  if (length(missing_columns) > 0) {
    stop(paste("Missing columns in data:", paste(missing_columns, collapse = ", ")))
  }
  # Filter the data based on the site and treatment
  filtered_data <- data[data$Site == site & data$Treatment == treatment, ]
  if (nrow(filtered_data) == 0) {
    stop("No data found for the specified season, site, subsite, and transect.")
  }
  
  # Brown Calculations
  ## Slope Correction (c)
  c <- mean(filtered_data$Slope)
  if (is.na(c)) {
    c <- 1
  } else {
    c <- round(sqrt(1+(c/100)^2), 2)
  }
  
  ## Nonhorizontal angle correction (a)
  a_03 <- 1.13
  
  ## Length of Sampling Line (ft)
  L_1hr <- round(samp_plane_1hr*sampling_points*3.28, 2)
  L_10hr <- round(samp_plane_10hr*sampling_points*3.28, 2)
  L_100hr <- round(samp_plane_100hr*sampling_points*3.28, 2)
  
  ## Tons per Acre
  tpa_1hr <- round((11.64*sum(filtered_data$count_1hr, na.rm = TRUE) * ad2_1hr * sg_1hr * a_03 * c) / L_1hr, 2)
  tpa_10hr <- round((11.64*sum(filtered_data$count_10hr, na.rm = TRUE) * ad2_10hr * sg_10hr * a_03 * c) / L_10hr, 2)
  tpa_100hr <- round((11.64*sum(filtered_data$count_100hr, na.rm = TRUE) * ad2_100hr * sg_100hr * a_03 * c) / L_100hr, 2)
  
  # Result
  result_03 <- data.frame(
    Size_Class = c("hr1", "hr10", "hr100"),
    Constant = 11.64,
    n = c(sum(filtered_data$count_1hr, na.rm = TRUE), 
          sum(filtered_data$count_10hr, na.rm = TRUE), 
          sum(filtered_data$count_100hr, na.rm = TRUE)),
    d2 = c(ad2_1hr, ad2_10hr, ad2_100hr),
    s = c(sg_1hr, sg_10hr, sg_100hr),
    a = a_03,
    c = c,
    NL_ft = c(L_1hr, L_10hr, L_100hr),
    NL_m = c(L_1hr/3.28, L_10hr/3.28, L_100hr/3.28),
    Tons_per_Acre = c(tpa_1hr, tpa_10hr, tpa_100hr),
    Kg_per_Ha = c(round(tpa_1hr * 2241.7, 2), round(tpa_10hr * 2241.7, 2), round(tpa_100hr * 2241.7, 2))
  )
  return(result_03)
}

brown_3plus_bin <- function(data, site, treatment, sampling_points,
                            # Default values for the parameters
                            samp_plane_full = 10,
                            sg_sound = 0.4,
                            sg_rotten = 0.3) {
  # Check if the data frame has the required columns
  required_columns <- c("Site", "Treatment", "Slope", "sound1", "sound2", "rotten1", "rotten2", "rotten3")
  
  missing_columns <- setdiff(required_columns, colnames(data))
  if (length(missing_columns) > 0) {
    stop(paste("Missing columns in data:", paste(missing_columns, collapse = ", ")))
  }
  # Filter the data based on the season, site, and transect
  filtered_data <- data[data$Site == site & data$Treatment == treatment, ]
  if (nrow(filtered_data) == 0) {
    stop("No data found for the specified site, subsite, and transect.")
  }
  # Brown Calculations
  ## Slope Correction (c)
  c <- mean(filtered_data$Slope)
  if (is.na(c)) {
    c <- 1
  } else {
    c <- round(sqrt(1+(c/100)^2), 2)
  }
  ## Nonhorizontal angle correction (a)
  a_3plus <- 1.00
  ## Length of Sampling Line (ft)
  L_full <- round(samp_plane_full*sampling_points*3.28, 2)
  ## Sum diameter for each 3+" sound and rotten (cm)
  sum_sound <- sum(filtered_data$sound1, filtered_data$sound2, na.rm = TRUE)
  sum_rotten <- sum(filtered_data$rotten1, filtered_data$rotten2, filtered_data$rotten3, na.rm = TRUE)
  ## Number of sound and rotten
  n_sound <- sum(!is.na(filtered_data$sound1)) + sum(!is.na(filtered_data$sound2))
  n_rotten <- sum(!is.na(filtered_data$rotten1)) + sum(!is.na(filtered_data$rotten2)) + sum(!is.na(filtered_data$rotten3))
  ## Average diameter for each 3+" sound and rotten (cm)
  ad_sound <- round(sum_sound / n_sound, 2)
  ad_rotten <- round(sum_rotten / n_rotten, 2)
  ## Sum of the squared diameters for each 3+" sound and rotten
  # square all non NA values in the sound and rotten columns and add them together (ft^2)
  ad2_sound <- round(sum((filtered_data$sound1*0.033)^2, (filtered_data$sound2*0.033)^2, na.rm = TRUE), 2)
  ad2_rotten <- round(sum((filtered_data$rotten1*0.033)^2, (filtered_data$rotten2*0.033)^2, (filtered_data$rotten3*0.033)^2, na.rm = TRUE), 2)
  
  ## Tons per Acre
  tpa_sound <- round((11.64*ad2_sound * sg_sound * a_3plus * c) / L_full, 2)
  tpa_rotten <- round((11.64*ad2_rotten * sg_rotten * a_3plus * c) / L_full, 2)
  
  ## Result
  result_3plus <- data.frame(
    Size_Class = c("S_3", "R_3"),
    Constant = 11.64,
    sum_d2 = c(ad2_sound, ad2_rotten),
    s = c(sg_sound, sg_rotten),
    a = a_3plus,
    c = c,
    NL_ft = L_full,
    NL_m = L_full/3.28,
    Tons_per_Acre = c(tpa_sound, tpa_rotten),
    Kg_per_Ha = c(round(tpa_sound * 2241.7, 2), round(tpa_rotten * 2241.7, 2)),
    sum_d_cm = c(sum_sound, sum_rotten),
    n = c(n_sound, n_rotten),
    ad_cm = c(ad_sound, ad_rotten)
  )
  return(result_3plus)
}

## By Treatment Only ----
# 1 hr, 10hr, 100 hr summary table function
brown_1hr_100hr_treat <- function(data, treatment, sampling_points,
                                # Default values for the parameters
                                samp_plane_1hr = 2,
                                samp_plane_10hr = 2,
                                samp_plane_100hr = 3,
                                samp_plane_full = 10,
                                ad2_1hr = 0.0151,
                                ad2_10hr = 0.289,
                                ad2_100hr = 2.76,
                                sg_1hr = 0.48,
                                sg_10hr = 0.48,
                                sg_100hr = 0.4) {
  # Check if the data frame has the required columns
  required_columns <- c("Treatment", "Slope", "count_1hr", "count_10hr", "count_100hr")
  
  missing_columns <- setdiff(required_columns, colnames(data))
  if (length(missing_columns) > 0) {
    stop(paste("Missing columns in data:", paste(missing_columns, collapse = ", ")))
  }
  # Filter the data based on the site and treatment
  filtered_data <- data[data$Treatment == treatment, ]
  if (nrow(filtered_data) == 0) {
    stop("No data found for the specified Treatment.")
  }
  
  # Brown Calculations
  ## Slope Correction (c)
  c <- mean(filtered_data$Slope)
  if (is.na(c)) {
    c <- 1
  } else {
    c <- round(sqrt(1+(c/100)^2), 2)
  }
  
  ## Nonhorizontal angle correction (a)
  a_03 <- 1.13
  
  ## Length of Sampling Line (ft)
  L_1hr <- round(samp_plane_1hr*sampling_points*3.28, 2)
  L_10hr <- round(samp_plane_10hr*sampling_points*3.28, 2)
  L_100hr <- round(samp_plane_100hr*sampling_points*3.28, 2)
  
  ## Tons per Acre
  tpa_1hr <- round((11.64*sum(filtered_data$count_1hr, na.rm = TRUE) * ad2_1hr * sg_1hr * a_03 * c) / L_1hr, 2)
  tpa_10hr <- round((11.64*sum(filtered_data$count_10hr, na.rm = TRUE) * ad2_10hr * sg_10hr * a_03 * c) / L_10hr, 2)
  tpa_100hr <- round((11.64*sum(filtered_data$count_100hr, na.rm = TRUE) * ad2_100hr * sg_100hr * a_03 * c) / L_100hr, 2)
  
  # Result
  result_03 <- data.frame(
    Size_Class = c("hr1", "hr10", "hr100"),
    Constant = 11.64,
    n = c(sum(filtered_data$count_1hr, na.rm = TRUE), 
          sum(filtered_data$count_10hr, na.rm = TRUE), 
          sum(filtered_data$count_100hr, na.rm = TRUE)),
    d2 = c(ad2_1hr, ad2_10hr, ad2_100hr),
    s = c(sg_1hr, sg_10hr, sg_100hr),
    a = a_03,
    c = c,
    NL_ft = c(L_1hr, L_10hr, L_100hr),
    NL_m = c(L_1hr/3.28, L_10hr/3.28, L_100hr/3.28),
    Tons_per_Acre = c(tpa_1hr, tpa_10hr, tpa_100hr),
    Kg_per_Ha = c(round(tpa_1hr * 2241.7, 2), round(tpa_10hr * 2241.7, 2), round(tpa_100hr * 2241.7, 2))
  )
  return(result_03)
}

brown_3plus_treat <- function(data, treatment, sampling_points,
                            # Default values for the parameters
                            samp_plane_full = 10,
                            sg_sound = 0.4,
                            sg_rotten = 0.3) {
  # Check if the data frame has the required columns
  required_columns <- c("Treatment", "Slope", "sound1", "sound2", "rotten1", "rotten2", "rotten3")
  
  missing_columns <- setdiff(required_columns, colnames(data))
  if (length(missing_columns) > 0) {
    stop(paste("Missing columns in data:", paste(missing_columns, collapse = ", ")))
  }
  # Filter the data based on the season, site, and transect
  filtered_data <- data[data$Treatment == treatment, ]
  if (nrow(filtered_data) == 0) {
    stop("No data found for the specified Treatment.")
  }
  # Brown Calculations
  ## Slope Correction (c)
  c <- mean(filtered_data$Slope)
  if (is.na(c)) {
    c <- 1
  } else {
    c <- round(sqrt(1+(c/100)^2), 2)
  }
  ## Nonhorizontal angle correction (a)
  a_3plus <- 1.00
  ## Length of Sampling Line (ft)
  L_full <- round(samp_plane_full*sampling_points*3.28, 2)
  ## Sum diameter for each 3+" sound and rotten (cm)
  sum_sound <- sum(filtered_data$sound1, filtered_data$sound2, na.rm = TRUE)
  sum_rotten <- sum(filtered_data$rotten1, filtered_data$rotten2, filtered_data$rotten3, na.rm = TRUE)
  ## Number of sound and rotten
  n_sound <- sum(!is.na(filtered_data$sound1)) + sum(!is.na(filtered_data$sound2))
  n_rotten <- sum(!is.na(filtered_data$rotten1)) + sum(!is.na(filtered_data$rotten2)) + sum(!is.na(filtered_data$rotten3))
  ## Average diameter for each 3+" sound and rotten (cm)
  ad_sound <- round(sum_sound / n_sound, 2)
  ad_rotten <- round(sum_rotten / n_rotten, 2)
  ## Sum of the squared diameters for each 3+" sound and rotten
  # square all non NA values in the sound and rotten columns and add them together (ft^2)
  ad2_sound <- round(sum((filtered_data$sound1*0.033)^2, (filtered_data$sound2*0.033)^2, na.rm = TRUE), 2)
  ad2_rotten <- round(sum((filtered_data$rotten1*0.033)^2, (filtered_data$rotten2*0.033)^2, (filtered_data$rotten3*0.033)^2, na.rm = TRUE), 2)
  
  ## Tons per Acre
  tpa_sound <- round((11.64*ad2_sound * sg_sound * a_3plus * c) / L_full, 2)
  tpa_rotten <- round((11.64*ad2_rotten * sg_rotten * a_3plus * c) / L_full, 2)
  
  ## Result
  result_3plus <- data.frame(
    Size_Class = c("S_3", "R_3"),
    Constant = 11.64,
    sum_d2 = c(ad2_sound, ad2_rotten),
    s = c(sg_sound, sg_rotten),
    a = a_3plus,
    c = c,
    NL_ft = L_full,
    NL_m = L_full/3.28,
    Tons_per_Acre = c(tpa_sound, tpa_rotten),
    Kg_per_Ha = c(round(tpa_sound * 2241.7, 2), round(tpa_rotten * 2241.7, 2)),
    sum_d_cm = c(sum_sound, sum_rotten),
    n = c(n_sound, n_rotten),
    ad_cm = c(ad_sound, ad_rotten)
  )
  return(result_3plus)
}

# Load Data ----
data <- read.csv("Field Data/Brown Transects/Raw_Brown_Data.csv")



# Quadrat Level ----
## 1hr, 10hr, 100hr ----
### SHCP ----
site <- "SHCP"
subsites <- c("U1", "B1", "B2")
transects <- c(1,2,3,4)
quadrats <- c(1,2,3,4,5,6)
result1_SHCP <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_tpa_1hr_100hr(data, site, subsite, transect, quadrat, sampling_points = 1, )
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Size_Class", "Constant", "n", "d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha")]
      result1_SHCP <- rbind(result1_SHCP, result)
    }
  }
}

subsites <- c("U2")
transects <- c(1,2)
result2_SHCP <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_tpa_1hr_100hr(data, site, subsite, transect, quadrat, sampling_points = 1, )
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Size_Class", "Constant", "n", "d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha")]
      result2_SHCP <- rbind(result2_SHCP, result)
    }
  }
}

### Finzel ----
site <- "FINZEL"
subsites <- c("U1")
transects <- c(1,2,5,6)
quadrats <- c(1,2,3,4,5,6)
result1_FINZEL <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_tpa_1hr_100hr(data, site, subsite, transect, quadrat, sampling_points = 1, )
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Size_Class", "Constant", "n", "d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha")]
      result1_FINZEL <- rbind(result1_FINZEL, result)
    }
  }
}

subsites <- c("B1")
transects <- c(1,2)
result2_FINZEL <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_tpa_1hr_100hr(data, site, subsite, transect, quadrat, sampling_points = 1, )
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Size_Class", "Constant", "n", "d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha")]
      result2_FINZEL <- rbind(result2_FINZEL, result)
    }
  }
}

### Dans ----
site <- "DANS"
subsites <- c("B1")
transects <- c(1)
quadrats <- c(11, 12, 13, 14, 15)
result1_DANS <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_tpa_1hr_100hr(data, site, subsite, transect, quadrat, sampling_points = 1, )
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- 1
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Size_Class", "Constant", "n", "d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha")]
      result1_DANS <- rbind(result1_DANS, result)
    }
  }
}

### Combined Outputs ----
tpa_quadrat_1hr_100hr <- rbind(result1_SHCP, result2_SHCP, result1_FINZEL, result2_FINZEL, result1_DANS)

write.csv(tpa_quadrat_1hr_100hr, "Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_byQuadrat_1hr_10hr_100hr.csv", row.names = FALSE)


## 3+ S/R ----
### SHCP ----
site <- "SHCP"
subsites <- c("U1", "B1", "B2")
transects <- c(1,2,3,4)
quadrats <- c(1,2,3,4,5,6)
result1_SHCP <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_tpa_3plus(data, site, subsite, transect, quadrat, sampling_points = 1)
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Size_Class", "Constant", "sum_d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha", "sum_d_cm", "n", "ad_cm")]
      result1_SHCP <- rbind(result1_SHCP, result)
    }
  }
}

subsites <- c("U2")
transects <- c(1,2)
result2_SHCP <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_tpa_3plus(data, site, subsite, transect, quadrat, sampling_points = 1)
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Size_Class", "Constant", "sum_d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha", "sum_d_cm", "n", "ad_cm")]
      result2_SHCP <- rbind(result2_SHCP, result)
    }
  }
}

### Finzel ----
site <- "FINZEL"
subsites <- c("U1")
transects <- c(1,2,5,6)
quadrats <- c(1,2,3,4,5,6)
result1_FINZEL <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_tpa_3plus(data, site, subsite, transect, quadrat, sampling_points = 1)
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Size_Class", "Constant", "sum_d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha", "sum_d_cm", "n", "ad_cm")]
      result1_FINZEL <- rbind(result1_FINZEL, result)
    }
  }
}

subsites <- c("B1")
transects <- c(1,2)
result2_FINZEL <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_tpa_3plus(data, site, subsite, transect, quadrat, sampling_points = 1)
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Size_Class", "Constant", "sum_d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha", "sum_d_cm", "n", "ad_cm")]
      result2_FINZEL <- rbind(result2_FINZEL, result)
    }
  }
}

### Dans ----
site <- "DANS"
subsites <- c("B1")
transects <- c(1)
quadrats <- c(11, 12, 13, 14, 15)
result1_DANS <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_tpa_3plus(data, site, subsite, transect, quadrat, sampling_points = 1)
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Size_Class", "Constant", "sum_d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha", "sum_d_cm", "n", "ad_cm")]
      result1_DANS <- rbind(result1_DANS, result)
    }
  }
}

### Combined Output ----
tpa_quadrat_3plus <- rbind(result1_SHCP, result2_SHCP, result1_FINZEL, result2_FINZEL, result1_DANS)
write.csv(tpa_quadrat_3plus, "Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_byQuadrat_3plus.csv", row.names = FALSE)


## Duff & Fuel ----
### SHCP ----
site <- "SHCP"
subsites <- c("U1", "B1", "B2")
transects <- c(1,2,3,4)
quadrats <- c(1,2,3,4,5,6)
result1_SHCP <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_duff_fuel(data, site, subsite, transect, quadrat)
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Ground", "n", "sum_cm", "sum_in", "av_cm", "av_in")]
      result1_SHCP <- rbind(result1_SHCP, result)
    }
  }
}
subsites <- c("U2")
transects <- c(1,2)
result2_SHCP <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_duff_fuel(data, site, subsite, transect, quadrat)
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Ground", "n", "sum_cm", "sum_in", "av_cm", "av_in")]
      result2_SHCP <- rbind(result2_SHCP, result)
    }
  }
}

### Finzel ----
site <- "FINZEL"
subsites <- c("U1")
transects <- c(1,2,5,6)
result1_FINZEL <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_duff_fuel(data, site, subsite, transect, quadrat)
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Ground", "n", "sum_cm", "sum_in", "av_cm", "av_in")]
      result1_FINZEL <- rbind(result1_FINZEL, result)
    }
  }
}
subsites <- c("B1")
transects <- c(1,2)
result2_FINZEL <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_duff_fuel(data, site, subsite, transect, quadrat)
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Ground", "n", "sum_cm", "sum_in", "av_cm", "av_in")]
      result2_FINZEL <- rbind(result2_FINZEL, result)
    }
  }
}

### Dans ----
site <- "DANS"
subsites <- c("B1")
transects <- c(1)
quadrats <- c(11,12,13,14,15)
result1_DANS <- NULL
for (subsite in subsites) {
  for (transect in transects) {
    for (quadrat in quadrats) {
      result <- brown_duff_fuel(data, site, subsite, transect, quadrat)
      result$Site <- site
      result$Subsite <- subsite
      result$Transect <- transect
      result$Quadrat <- quadrat
      result <- result[, c("Site", "Subsite", "Transect", "Quadrat", "Ground", "n", "sum_cm", "sum_in", "av_cm", "av_in")]
      result1_DANS <- rbind(result1_DANS, result)
    }
  }
}

### Combined Output----
tpa_quadrat_duff_fuel <- rbind(result1_SHCP, result2_SHCP, result1_FINZEL, result2_FINZEL, result1_DANS)
write.csv(tpa_quadrat_duff_fuel, "Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_byQuadrat_duff_fuel.csv", row.names = FALSE)


## Quadrat Combined Sheet ----
# Data sheet with all quadrat data combined
tpa_quadrat_1hr_100hr <- read.csv("Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_byQuadrat_1hr_10hr_100hr.csv")
tpa_quadrat_3plus <- read.csv("Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_byQuadrat_3plus.csv")
tpa_quadrat_duff_fuel <- read.csv("Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_byQuadrat_duff_fuel.csv")

quadrat_small <- tpa_quadrat_1hr_100hr %>% 
  select(Site, Subsite, Transect, Quadrat, Size_Class, Kg_per_Ha)
quadrat_large <- tpa_quadrat_3plus %>%
  select(Site, Subsite, Transect, Quadrat, Size_Class, Kg_per_Ha)
quadrat_int <- rbind(quadrat_small, quadrat_large)
quadrat_duff <- tpa_quadrat_duff_fuel %>%
  filter(Ground == "Duff") %>%
  select(Site, Subsite, Transect, Quadrat, av_cm) %>% 
  rename(duff_av_cm = av_cm)
quadrat_fuel <- tpa_quadrat_duff_fuel %>%
  filter(Ground == "Fuel") %>%
  select(Site, Subsite, Transect, Quadrat, av_cm) %>% 
  rename(fuel_av_cm = av_cm)
quadrat_duff_fuel <- merge(quadrat_duff, quadrat_fuel, by = c("Site", "Subsite", "Transect", "Quadrat"), all = TRUE)

brown_quadrat <- merge(quadrat_int, quadrat_duff_fuel, by = c("Site", "Subsite", "Transect", "Quadrat"), all = TRUE)

size_order <- c("hr1", "hr10", "hr100", "R_3", "S_3")

brown_quadrat <- brown_quadrat %>% 
  arrange(Site, Subsite, Transect, Quadrat, match(Size_Class, size_order)) %>% 
  group_by(Site, Subsite, Transect, Quadrat) %>% 
  pivot_wider(names_from = Size_Class, values_from = Kg_per_Ha)

write.csv(brown_quadrat, "Field Data/Brown Transects/Brown_byQuadrat.csv", row.names = FALSE)

# Subsite Level ----
## 1hr, 10hr, 100hr ----
### SHCP ----
site <- "SHCP"
subsites <- c("U1", "U2", "B1", "B2")
result1_SHCP <- NULL
for (subsite in subsites) {
  transect <- c(1,2)
  result <- brown_tpa_1hr_100hr(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 12
  result <- result[, c("Site", "Subsite", "Transect", "Size_Class", "Constant", "n", "d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha")]
  result1_SHCP <- rbind(result1_SHCP, result)
}

subsites <- c("U1", "B1", "B2")
result2_SHCP <- NULL
for (subsite in subsites) {
  transect <- c(3,4)
  result <- brown_tpa_1hr_100hr(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 34
  result <- result[, c("Site", "Subsite", "Transect", "Size_Class", "Constant", "n", "d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha")]
  result2_SHCP <- rbind(result2_SHCP, result)
}

### Finzel ----
site <- "FINZEL"
subsites <- c("U1", "B1")
result1_FINZEL <- NULL
for (subsite in subsites) {
  transect <- c(1,2)
  result <- brown_tpa_1hr_100hr(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 12
  result <- result[, c("Site", "Subsite", "Transect", "Size_Class", "Constant", "n", "d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha")]
  result1_FINZEL <- rbind(result1_FINZEL, result)
}

subsites <- c("U1")
result2_FINZEL <- NULL
for (subsite in subsites) {
  transect <- c(5,6)
  result <- brown_tpa_1hr_100hr(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 56
  result <- result[, c("Site", "Subsite", "Transect", "Size_Class", "Constant", "n", "d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha")]
  result2_FINZEL <- rbind(result2_FINZEL, result)
}

### Dans ----
site <- "DANS"
subsites <- "B1"
result1_DANS <- NULL
for (subsite in subsites) {
  transect <- 1
  result <- brown_tpa_1hr_100hr(data, site, subsite, transect, quadrat = c(11,12,13,14,15))
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 1
  result <- result[, c("Site", "Subsite", "Transect", "Size_Class", "Constant", "n", "d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha")]
  result1_DANS <- rbind(result1_DANS, result)
}

### Combined Outputs ----
tpa_transect_1hr_100hr <- rbind(result1_SHCP, result2_SHCP, result1_FINZEL, result2_FINZEL, result1_DANS)

write.csv(tpa_transect_1hr_100hr, "Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_bySubsite_1hr_10hr_100hr.csv", row.names = FALSE)


## 3+ S/R  ----
### SHCP ----
site <- "SHCP"
subsites <- c("U1", "U2", "B1", "B2")
result1_SHCP <- NULL
for (subsite in subsites) {
  transect <- c(1,2)
  result <- brown_tpa_3plus(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 12
  result <- result[, c("Site", "Subsite", "Transect", "Size_Class", "Constant", "sum_d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha", "sum_d_cm", "n", "ad_cm")]
  result1_SHCP <- rbind(result1_SHCP, result)
}

subsites <- c("U1", "B1", "B2")
result2_SHCP <- NULL
for (subsite in subsites) {
  transect <- c(3,4)
  result <- brown_tpa_3plus(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 34
  result <- result[, c("Site", "Subsite", "Transect", "Size_Class", "Constant", "sum_d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha", "sum_d_cm", "n", "ad_cm")]
  result2_SHCP <- rbind(result2_SHCP, result)
}

### Finzel ----
site <- "FINZEL"
subsites <- c("U1", "B1")
result1_FINZEL <- NULL
for (subsite in subsites) {
  transect <- c(1,2)
  result <- brown_tpa_3plus(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 12
  result <- result[, c("Site", "Subsite", "Transect", "Size_Class", "Constant", "sum_d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha", "sum_d_cm", "n", "ad_cm")]
  result1_FINZEL <- rbind(result1_FINZEL, result)
}

subsites <- c("U1")
result2_FINZEL <- NULL
for (subsite in subsites) {
  transect <- c(5,6)
  result <- brown_tpa_3plus(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 56
  result <- result[, c("Site", "Subsite", "Transect", "Size_Class", "Constant", "sum_d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha", "sum_d_cm", "n", "ad_cm")]
  result2_FINZEL <- rbind(result2_FINZEL, result)
}

### Dans ----
site <- "DANS"
subsites <- c("B1")
result1_DANS <- NULL
for (subsite in subsites) {
  transect <- c(1)
  result <- brown_tpa_3plus(data, site, subsite, transect, quadrat = c(11,12,13,14,15))
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 1
  result <- result[, c("Site", "Subsite", "Transect", "Size_Class", "Constant", "sum_d2", "s", "a", "c", "NL_ft", "NL_m", "Tons_per_Acre", "Kg_per_Ha", "sum_d_cm", "n", "ad_cm")]
  result1_DANS <- rbind(result1_DANS, result)
}

### Combined Output ----
tpa_transect_3plus <- rbind(result1_SHCP, result2_SHCP, result1_FINZEL, result2_FINZEL, result1_DANS)
write.csv(tpa_transect_3plus, "Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_bySubsite_3plus.csv", row.names = FALSE)


## Duff & Fuel ----
### SHCP ----
site <- "SHCP"
subsites <- c("U1", "U2", "B1", "B2")
result1_SHCP <- NULL
for (subsite in subsites) {
  transect <- c(1,2)
  result <- brown_duff_fuel(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 12
  result <- result[, c("Site", "Subsite", "Transect", "Ground", "n", "sum_cm", "sum_in", "av_cm", "av_in")]
  result1_SHCP <- rbind(result1_SHCP, result)
}

subsites <- c("U1", "B1", "B2")
result2_SHCP <- NULL
for (subsite in subsites) {
  transect <- c(3,4)
  result <- brown_duff_fuel(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 34
  result <- result[, c("Site", "Subsite", "Transect", "Ground", "n", "sum_cm", "sum_in", "av_cm", "av_in")]
  result2_SHCP <- rbind(result2_SHCP, result)
}

### Finzel ----
site <- "FINZEL"
subsites <- c("U1", "B1")
result1_FINZEL <- NULL
for (subsite in subsites) {
  transect <- c(1,2)
  result <- brown_duff_fuel(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 12
  result <- result[, c("Site", "Subsite", "Transect", "Ground", "n", "sum_cm", "sum_in", "av_cm", "av_in")]
  result1_FINZEL <- rbind(result1_FINZEL, result)
}

subsites <- c("U1")
result2_FINZEL <- NULL
for (subsite in subsites) {
  transect <- c(5,6)
  result <- brown_duff_fuel(data, site, subsite, transect)
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 56
  result <- result[, c("Site", "Subsite", "Transect", "Ground", "n", "sum_cm", "sum_in", "av_cm", "av_in")]
  result2_FINZEL <- rbind(result2_FINZEL, result)
}

### Dans ----
site <- "DANS"
subsites <- c("B1")
result1_DANS <- NULL
for (subsite in subsites) {
  transect <- c(1)
  result <- brown_duff_fuel(data, site, subsite, transect, quadrat = c(11,12,13,14,15))
  result$Site <- site
  result$Subsite <- subsite
  result$Transect <- 1
  result <- result[, c("Site", "Subsite", "Transect", "Ground", "n", "sum_cm", "sum_in", "av_cm", "av_in")]
  result1_DANS <- rbind(result1_DANS, result)
}

### Combined Output ----
tpa_transect_duff_fuel <- rbind(result1_SHCP, result2_SHCP, result1_FINZEL, result2_FINZEL, result1_DANS)
write.csv(tpa_transect_duff_fuel, "Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_bySubsite_duff_fuel.csv", row.names = FALSE)


## Subsite Combined Sheet ----
subsite_small <- read.csv("Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_bySubsite_1hr_10hr_100hr.csv")
subsite_3plus <- read.csv("Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_bySubsite_3plus.csv")
subsite_duff_fuel <- read.csv("Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_bySubsite_duff_fuel.csv")

subsite_small <- subsite_small %>% 
  select(Site, Subsite, Transect, Size_Class, Kg_per_Ha)
subsite_3plus <- subsite_3plus %>%
  select(Site, Subsite, Transect, Size_Class, Kg_per_Ha)
subsite_small_3plus <- rbind(subsite_small, subsite_3plus)
rm(subsite_small, subsite_3plus)
subsite_duff <- subsite_duff_fuel %>%
  filter(Ground == "Duff") %>%
  select(Site, Subsite, Transect, av_cm) %>% 
  rename(duff_av_cm = av_cm)
subsite_fuel <- subsite_duff_fuel %>%
  filter(Ground == "Fuel") %>%
  select(Site, Subsite, Transect, av_cm) %>% 
  rename(fuel_av_cm = av_cm)
subsite_duff_fuel <- merge(subsite_duff, subsite_fuel, by = c("Site", "Subsite", "Transect"), all = TRUE)
rm(subsite_duff, subsite_fuel)

brown_transect <- merge(subsite_small_3plus, subsite_duff_fuel, by = c("Site", "Subsite", "Transect"), all = TRUE)
rm(subsite_duff_fuel, subsite_small_3plus)

size_order <- c("hr1", "hr10", "hr100", "R_3", "S_3")

brown_transect <- brown_transect %>% 
  arrange(Site, Subsite, Transect, match(Size_Class, size_order)) %>% 
  group_by(Site, Subsite, Transect) %>% 
  pivot_wider(names_from = Size_Class, values_from = Kg_per_Ha)

write.csv(brown_transect, "Field Data/Brown Transects/Brown_bySubsite.csv", row.names = FALSE)

# Fuel by Site & Treatment ----
sites <- c("SHCP", "FINZEL")
treatments <- unique(data$Treatment)

brown_small1 <- NULL
for (site in sites) {
  for (treat in treatments) {
    sampling_points <- nrow(subset(data, Site == site & Treatment == treat))
    result <- brown_1hr_100hr_bin(data, site, treat, sampling_points)
    result$Site <- site
    result$Treatment <- treat
    brown_small1 <- rbind(brown_small1, result)
  }
}

sites <- c("DANS")
treatments <- c("Burned")

brown_small2 <- NULL
for (site in sites) {
  for (treat in treatments) {
    sampling_points <- nrow(subset(data, Site == site & Treatment == treat))
    result <- brown_1hr_100hr_bin(data, site, treat, sampling_points)
    result$Site <- site
    result$Treatment <- treat
    brown_small2 <- rbind(brown_small2, result)
  }
}

brown_small <- rbind (brown_small1, brown_small2)


brown_small <- brown_small %>% 
  select(Site, Treatment, Size_Class, Kg_per_Ha)


sites <- c("SHCP", "FINZEL")
treatments <- unique(data$Treatment)

brown_large1 <- NULL
for (site in sites) {
  for (treat in treatments) {
    sampling_points <- nrow(subset(data, Site == site & Treatment == treat))
    result <- brown_3plus_bin(data, site, treat, sampling_points)
    result$Site <- site
    result$Treatment <- treat
    brown_large1 <- rbind(brown_large1, result)
  }
}

sites <- c("DANS")
treatments <- c("Burned")

brown_large2 <- NULL
for (site in sites) {
  for (treat in treatments) {
    sampling_points <- nrow(subset(data, Site == site & Treatment == treat))
    result <- brown_3plus_bin(data, site, treat, sampling_points)
    result$Site <- site
    result$Treatment <- treat
    brown_large2 <- rbind(brown_large2, result)
  }
}

brown_large <- rbind(brown_large1, brown_large2)

brown_large <- brown_large %>%
  select(Site, Treatment, Size_Class, Kg_per_Ha)

brown_int <- rbind(brown_small, brown_large)
write.csv(brown_int, "Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_Loading_Site.csv", row.names = F)

# average duff and fuel for each row in data
brown_df <- data
brown_df$duff_av <- round((brown_df$duff1 + brown_df$duff2)/2, 2)
brown_df$fuel_av <- round((brown_df$fuel1 +brown_df$fuel2 +brown_df$fuel3)/3, 2)

df_SHCP_burn <- subset(brown_df, Site == "SHCP" & Treatment == "Burned")
d_SHCP_burn <- round(sum(df_SHCP_burn$duff_av)/nrow(df_SHCP_burn), 2)
f_SHCP_burn <- round(sum(df_SHCP_burn$fuel_av)/nrow(df_SHCP_burn), 2)

df_SHCP_unburn <- subset(brown_df, Site == "SHCP" & Treatment == "Unburned")
d_SHCP_unburn <- round(sum(df_SHCP_unburn$duff_av)/nrow(df_SHCP_unburn), 2)
f_SHCP_unburn <- round(sum(df_SHCP_unburn$fuel_av)/nrow(df_SHCP_unburn), 2)

df_FINZEL_burn <- subset(brown_df, Site == "FINZEL" & Treatment == "Burned")
d_FINZEL_burn <- round(sum(df_FINZEL_burn$duff_av)/nrow(df_FINZEL_burn), 2)
f_FINZEL_burn <- round(sum(df_FINZEL_burn$fuel_av)/nrow(df_FINZEL_burn), 2)

df_FINZEL_unburn <- subset(brown_df, Site == "FINZEL" & Treatment == "Unburned")
d_FINZEL_unburn <- round(sum(df_FINZEL_unburn$duff_av)/nrow(df_FINZEL_unburn), 2)
f_FINZEL_unburn <- round(sum(df_FINZEL_unburn$fuel_av)/nrow(df_FINZEL_unburn), 2)

df_DANS_burn <- subset(brown_df, Site == "DANS" & Treatment == "Burned")
d_DANS_burn <- round(sum(df_DANS_burn$duff_av)/nrow(df_DANS_burn), 2)
f_DANS_burn <- round(sum(df_DANS_burn$fuel_av)/nrow(df_DANS_burn), 2)

brown_df <- data.frame(Site = c("SHCP", "SHCP", "FINZEL", "FINZEL", "DANS"),
                       Treatment = c("Burned", "Unburned", "Burned", "Unburned", "Burned"),
                       duff_av = c(d_SHCP_burn, d_SHCP_unburn, d_FINZEL_burn, d_FINZEL_unburn, d_DANS_burn),
                       fuel_av = c(f_SHCP_burn, f_SHCP_unburn, f_FINZEL_burn, f_FINZEL_unburn, f_DANS_burn))

write.csv(brown_df, "Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_DF_Site.csv", row.names = F)

## Combined Data Sheet ----

brown_int <- read.csv("Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_Loading_Site.csv")
brown_df <- read.csv("Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_DF_Site.csv")

brown_site <- merge(brown_int, brown_df, by = c("Site", "Treatment"), all = TRUE)
rm(brown_int, brown_df)

size_order <- c("hr1", "hr10", "hr100", "R_3", "S_3")

brown_site <- brown_site %>% 
  arrange(Site, Treatment, match(Size_Class, size_order)) %>% 
  group_by(Site, Treatment) %>% 
  pivot_wider(names_from = Size_Class, values_from = Kg_per_Ha)

write.csv(brown_site, "Field Data/Brown Transects/Brown_bySite.csv", row.names = FALSE)

# Fuel by Treatment Only ----
treatments <- unique(data$Treatment)

brown_small <- NULL
for (treat in treatments) {
  sampling_points <- nrow(subset(data, Treatment == treat))
  result <- brown_1hr_100hr_treat(data, treat, sampling_points)
  result$Treatment <- treat
  brown_small <- rbind(brown_small, result)
}


brown_small <- brown_small %>% 
  select(Treatment, Size_Class, Kg_per_Ha)

brown_large <- NULL
for (treat in treatments) {
  sampling_points <- nrow(subset(data, Treatment == treat))
  result <- brown_3plus_treat(data, treat, sampling_points)
  result$Treatment <- treat
  brown_large <- rbind(brown_large, result)
}

brown_large <- brown_large %>%
  select(Treatment, Size_Class, Kg_per_Ha)

brown_int <- rbind(brown_small, brown_large)
write.csv(brown_int, "Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_Loading_Treatment.csv", row.names = F)

# average duff and fuel for each row in data
brown_df <- data
brown_df$duff_av <- round((brown_df$duff1 + brown_df$duff2)/2, 2)
brown_df$fuel_av <- round((brown_df$fuel1 +brown_df$fuel2 +brown_df$fuel3)/3, 2)

df_burn <- subset(brown_df, Treatment == "Burned")
d_burn <- round(sum(df_burn$duff_av)/nrow(df_burn), 2)
f_burn <- round(sum(df_burn$fuel_av)/nrow(df_burn), 2)

df_unburn <- subset(brown_df, Treatment == "Unburned")
d_unburn <- round(sum(df_unburn$duff_av)/nrow(df_unburn), 2)
f_unburn <- round(sum(df_unburn$fuel_av)/nrow(df_unburn), 2)

brown_df <- data.frame(Treatment = c("Burned", "Unburned"),
                       duff_av = c(d_burn, d_unburn),
                       fuel_av = c(f_burn, f_unburn))

write.csv(brown_df, "Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_DF_Treatment.csv", row.names = F)

## Combined Data Sheet ----

brown_int <- read.csv("Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_Loading_Treatment.csv")
brown_df <- read.csv("Field Data/Brown Transects/Intermediate_Data_Sheets/Brown_DF_Treatment.csv")

brown_treat <- merge(brown_int, brown_df, by = c("Treatment"), all = TRUE)
rm(brown_int, brown_df)

size_order <- c("hr1", "hr10", "hr100", "R_3", "S_3")

brown_treat <- brown_treat %>% 
  arrange(Treatment, match(Size_Class, size_order)) %>% 
  group_by(Treatment) %>% 
  pivot_wider(names_from = Size_Class, values_from = Kg_per_Ha)

write.csv(brown_treat, "Field Data/Brown Transects/Brown_byTreatment.csv", row.names = FALSE)
