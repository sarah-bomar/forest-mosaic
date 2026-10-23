#' @title DEM 10m point extraction
#' @description Derive slope, transformed aspect, tpi, twi, topo_class (ridge, slope, valley), and asp_class (warm/cool) for all field sampling points
#' @author Sarah Bomar

# 0. Setup and Config ----
library(terra)
library(sf)
library(dplyr)
library(here)
library(furrr)

dem_path <- here("02_Data/raw/ch1_DEM_10m.tif")
extract_points <- here("02_Data/raw/ch1_all_sampling_points/ch1_all_sampling_points.shp")
output_path <- here("02_Data/processed/ch1_dem_sphere.csv")

num_cores <- availableCores() - 2
plan(multisession, workers = num_cores)

# 1. Load DEM rasters and stitch them together----
dem_files <- list.files(dem_path, pattern = "\\.tif$", full.names = TRUE)

# 2. Load sampling points----
sampling_points <- st_read(extract_points)

# 3. Reproject sampling points to match dem CRS (NAD83 MD meters, EPSG:6487 to NAD83, EPSG:4269)----
sampling_points <- st_transform(sampling_points, crs = crs(dem_raster))
# check that crs matches
crs(dem_raster) == crs(sampling_points)

# 4. Calculate slope, aspect, transformed aspect, TPI, TWI from the digital elevation model----
slope <- terrain(dem_raster, v = "slope")
aspect <- terrain(dem_raster, v = "aspect")
tpi <- terrain(dem_raster, v = "TPI")

# transform aspect to a scale of 0-1, where 0 = north, 0.5 = south, and 1 = north again
transformed_aspect <- (cos((aspect - 180) * pi / 180) + 1) / 2

# twi not in the terrain() function, so we will calculate it manually using the formula: TWI = ln(a / tan(b)), where a is the upslope contributing area and b is the slope in radians
# upslope contributing area (a) can be calculated using the flow accumulation function, which is available in the terra package
flow_accumulation <- terra::flowacc(dem_raster)

# 5. Extract all variables at sampling points, adding elevation (straight from DEM)----
# result should be a csv with the sampling Plot_ID, the lat/lon coordinates, and the extracted values for slope, aspect, transformed aspect, TPI, TWI, and elevation
slope_vals <- extract(slope, sampling_points, method = "bilinear")
aspect_vals <- extract(aspect, sampling_points, method = "bilinear")
transformed_aspect_vals <- extract(transformed_aspect, sampling_points, method = "bilinear")
tpi_vals <- extract(tpi, sampling_points, method = "bilinear")
twi_vals <- extract(twi, sampling_points, method = "bilinear")
elev_vals <- extract(dem_raster, sampling_points, method = "bilinear")

# 6. Combine extracted values into a single data frame----
extracted_df <- sampling_points %>%
  st_drop_geometry() %>%
  mutate(
    slope = slope_vals[, 2],
    aspect = aspect_vals[, 2],
    transformed_aspect = transformed_aspect_vals[, 2],
    tpi = tpi_vals[, 2],
    twi = twi_vals[, 2],
    elevation = elev_vals[, 2]
  ) 


