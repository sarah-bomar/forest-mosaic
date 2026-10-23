#' @title DEM 10m point extraction
#' @description Derive slope, transformed aspect, tpi, twi, topo_class (ridge, slope, valley), and asp_class (warm/cool) for all field sampling points
#' @author Sarah Bomar

# 0. Setup and Config ----
library(terra)
library(sf)
library(dplyr)
library(here)
library(whitebox)

dem_path <- here("02_Data/raw/ch1_DEM_10m.tif")
sampling_points <- here("02_Data/raw/ch1_all_sampling_points/ch1_all_sampling_points.shp")
output_path <- here("02_Data/processed/ch1_vars_dem.csv")

# 1. Load DEM raster and sampling points and match projection----
dem_rast <- rast(dem_path)
sampling_points <- st_read(sampling_points)

# Best practice not to reproject raster before extracting these topographic variables
sampling_points <- st_transform(sampling_points, crs(dem_rast))
# check that crs matches
crs(dem_rast) == crs(sampling_points)

# 2. Derive elevation, slope, aspect, TPI ----
slope_asp_tpi <- terrain(dem_rast, v = c("slope", "aspect", "TPI"))
# merge slope_asp_tpi with dem rast, dem_rast values column name is "elev" and should be the first column in the raster stack
names(dem_rast) <- "elev"
slope_asp_tpi <- c(dem_rast, slope_asp_tpi)


# 3. Derive TWI ----
# twi not available in terrain(), so have to use whitebox tools
# step 1: breach depressions to preserve microwetlands and avoid sinks in the DEM
# ? Citation: Breaching depressions is better than filling depressions for TWI calculation
wbt_init()
wbt_fill_depressions(dem_path, output = "02_Data/processed/ch1_DEM_10m_breached.tif")

# step 2: calculate Specific Catchment Area using D-Infinity
# ? Citation: d-infinity better in mountain ranges
wbt_d_inf_flow_accumulation(here("02_Data/processed/ch1_DEM_10m_breached.tif"), output = here("02_Data/processed/ch1_DEM_10m_dinf_accum.tif"))

# step 3: pull slope (again)
wbt_slope(here("02_Data/processed/ch1_DEM_10m_breached.tif"), output = here("02_Data/processed/ch1_DEM_10m_slope.tif"))

# step 4: calculate TWI
wbt_wetness_index(sca = here("02_Data/processed/ch1_DEM_10m_dinf_accum.tif"), slope = here("02_Data/processed/ch1_DEM_10m_slope.tif"), output = here("02_Data/processed/ch1_DEM_10m_twi.tif"))

twi <- rast("02_Data/processed/ch1_DEM_10m_twi.tif")

# step 5: add twi to slope_asp_tpi as "twi"
names(twi) <- "twi"
slope_asp_tpi <- c(slope_asp_tpi, twi)

# 4. Transformed Aspect ----
## Northness & Eastness Version ----
# North: northness = 1, South: northness = -1, East: eastness = 1, West: eastness = -1
aspect_rad <- slope_asp_tpi$aspect * pi / 180
northness <- cos(aspect_rad)
eastness <- sin(aspect_rad)
names(northness) <- "northness"
names(eastness) <- "eastness"

# add to slope_asp_tpi
slope_asp_tpi <- c(slope_asp_tpi, northness, eastness)

## Beers Transformed Aspect Version ----
# Beers, Thomas W., Peter E. Dress, and Lee C. Wensel. “Notes and Observations: Aspect Transformation in Site Productivity Research.” Journal of Forestry 64, no. 10 (1966): 691–92. https://doi.org/10.1093/jof/64.10.691.
# * Only for use when explicitly evaluating the NE-SW gradient. 
# 2: northeast-facing; 1: northwest or southeast facing: 0: southwest-facing
beers_aspect <- cos(45 - slope_asp_tpi$aspect) + 1
names(beers_aspect) <- "beers_aspect"

# add to slope_asp_tpi
slope_asp_tpi <- c(slope_asp_tpi, beers_aspect)

# 5. Extract all dem derived variables for all sampling points ----
sampling_points_dem <- cbind(sampling_points, terra::extract(slope_asp_tpi, sampling_points))

# convert geometry to lat/lon columns in NAD83 and convert to data frame
sampling_points_df <- sampling_points_dem |> 
  st_transform(crs = 4269) |> 
  mutate(lat_NAD83 = st_coordinates(sampling_points_dem)[,2],
         lon_NAD83 = st_coordinates(sampling_points_dem)[,1]) |> 
  st_drop_geometry() |> 
  select(Plot_ID, lat_NAD83, lon_NAD83, elev, slope, aspect, northness, eastness, beers_aspect, TPI, twi) |>
  rename(tpi = TPI) |>
  as.data.frame()

# 6. Assign TPI and Aspect Classes ----
sampling_points_df <- sampling_points_df |>
  mutate(tpi_class = case_when(
    tpi > 0.5 ~ "ridge",
    tpi < -0.5 ~ "valley",
    TRUE ~ "slope"
  )) |>
  mutate(aspect_class = case_when(
    slope < 2 ~ "Flat (No Aspect)",
    aspect >= 135 & aspect < 315 ~ "Warm (S/W)",
    TRUE ~ "Cool (N/E)"
  ))

# 6. Write to CSV ----
write.csv(sampling_points_df, output_path, na = "", row.names = FALSE)
