# ==============================================================================
# ALL CHAPTERS
# SATELLITE/AERIAL DATA CLEANING
# ==============================================================================
# AUTHOR: Sarah Bomar
# DATE: 2.18.26

# SETUP -------------------------------------------------------------------
library(terra)
library(sf)
library(tidyverse)

ecor <- st_read("/Volumes/Crucial_X10/ROI Shapefiles/Ridge_Valley_NAD83/Ridge_and_Valley.shp")
# Define the target CRS: NAD83 (EPSG:4269)
# EPSG:4269 is the standard code for NAD83 (Latitude/Longitude)
target_crs <- "EPSG:4269"

# USGS 3DEP -------------------------------------------------------------------
# 1. Get list of files
tif_files <- list.files("Public_Datasets/USGS_3DEP_DEM", pattern = "\\.tif$", full.names = TRUE)

# 2. Create a Virtual Raster (VRT)
# This mosaics them instantly without writing a massive file to disk
vrt_mosaic <- vrt(tif_files)

# Check if CRS matches, if not, project the vector to match the raster
if (crs(ecor) != crs(vrt_mosaic)) {
  study_area <- st_transform(ecor, crs(vrt_mosaic))
}

# 3. Crop and Mask
# Crop: cuts the extent box
# Mask: turns everything outside the polygon shape to NA (optional, removes white corners)
final_dem <- crop(vrt_mosaic, study_area)
final_dem <- mask(final_dem, study_area)

# 4. Reproject to NAD83
final_dem <- project(final_dem, target_crs, method = "bilinear")

# 5. Save the final "Golden Tile" to disk
writeRaster(final_dem, "Cropped_Projected/USGS DEM/usgs_dem_rv_nad83.tif", overwrite=TRUE)

# 6. Plot to check
plot(final_dem, main = "Cropped DEM")
lines(study_area)

# CHELSA DATA ---------------------------------------------------------------------
## NAD83 -----------------
# --- CONFIGURATION ---
input_dir   <- "Public_Datasets/CHELSA"      # Top-level folder containing all CHELSA subfolders
output_dir  <- "Cropped_Projected/CHELSA"    # Where you want the cropped files

# Create output directory if it doesn't exist
if (!dir.exists(output_dir)) dir.create(output_dir)

# --- 1. LOAD & PREPARE ---
# Get list of all .tif files recursively (looks inside all subfolders)
tif_files <- list.files(input_dir, pattern = "\\.tif$", full.names = TRUE, recursive = TRUE)

print(paste("Found", length(tif_files), "files to process."))

# --- 2. BATCH PROCESS ---
for (f in tif_files) {
  
  # A. Open the raster (Lazy load - doesn't read into memory yet)
  r <- rast(f)
  
  # B. Project Vector to match Raster
  # CHELSA is usually WGS84 (EPSG:4326). We move the vector to the raster's CRS
  # to define the cutline correctly.
  study_area_proj <- st_transform(ecor, crs(r))
  
  # C. Crop and Mask
  # Crop: Shrinks the extent to the bounding box
  # Mask: Sets pixels outside the polygon to NA
  r_crop <- crop(r, study_area_proj)
  r_mask <- mask(r_crop, study_area_proj)
  
  # D. Reproject Raster to Target (NAD83)
  # 'bilinear' is essential for continuous climate data
  r_final <- project(r_mask, target_crs, method = "bilinear")
  
  # E. Save to new folder
  # Get original filename
  out_name <- basename(f)
  out_path <- file.path(output_dir, out_name)
  
  writeRaster(r_final, out_path, overwrite = TRUE)
  
  print(paste("Processed:", out_name))
}

print("Batch processing complete.")

## WGS84 ------------------------------------------
# --- CONFIGURATION ---
input_dir   <- "Public_Datasets/CHELSA"      # Top-level folder containing all CHELSA subfolders
output_dir  <- 'Cropped_Projected/CHELSA_WGS84'    # Where you want the cropped files

# --- 1. LOAD & PREPARE ---
# Get list of all .tif files recursively (looks inside all subfolders)
tif_files <- list.files(input_dir, pattern = "\\.tif$", full.names = TRUE, recursive = TRUE)

print(paste("Found", length(tif_files), "files to process."))

# --- 2. BATCH PROCESS ---
for (f in tif_files) {
  
  # A. Open the raster (Lazy load - doesn't read into memory yet)
  r <- rast(f)
  
  # B. Project Vector to match Raster
  # CHELSA is usually WGS84 (EPSG:4326). We move the vector to the raster's CRS
  # to define the cutline correctly.
  study_area_proj <- st_transform(ecor, crs(r))
  
  # C. Crop and Mask
  # Crop: Shrinks the extent to the bounding box
  # Mask: Sets pixels outside the polygon to NA
  r_crop <- crop(r, study_area_proj)
  r_mask <- mask(r_crop, study_area_proj)
  
  # D. Save to new folder
  # Get original filename
  out_name <- basename(f)
  out_path <- file.path(output_dir, out_name)
  
  writeRaster(r_mask, out_path, overwrite = TRUE)
  
  print(paste("Processed:", out_name))
}

print("Batch processing complete.")


# Sentinel-2 -------------------------------------------------------------------
# First need to stitch the files back together that got split while downloading

## Configuration pt 1
input_dir   <- "Public_Datasets/Sentinel_2" 
output_dir <- "Public_Datasets/Sentinel_2/Merged_S2_Files"

## Get files
all_files <- list.files(input_dir, pattern = "\\.tif$", full.names = TRUE)

## Extract "Base" Names
file_names <- basename(all_files)
base_names <- unique(sub("-[0-9]+-[0-9]+\\.tif$", "", file_names))
print(paste("Found", length(base_names), "unique time periods to process. Expecting 15"))

## Loop and Merge
for (base in base_names){
  # Find the 2 files that match the current base name
  matching_shards <- grep(paste0("^", base, "-"), file_names, value = TRUE)
  full_shard_paths <- file.path(input_dir, matching_shards)
  
  # Check to make sure we actually found exactly 2 files for each time period
  if (length(full_shard_paths) == 2){
    print(paste("Stitching the 2 tiles for:", base, "..."))
    
    # Put the 2 shards into a terra collection
    tile_collection <- sprc(full_shard_paths)
    
    # Mosaic them together
    merged_raster <- mosaic(tile_collection)
    
    # Save hte new file using the clean base name
    out_path <- file.path(output_dir, paste0(base, ".tif"))
    writeRaster(merged_raster, out_path, overwrite = TRUE)
  } else {
    # This will warn if a year/season is missing a file or has too many
    print(paste("WARNING: Found", length(full_shard_paths), "files for", base, "- Skipping."))
  }
}
print("All merging complete. Should now have 15 files")

# --- CONFIGURATION ---
input_dir   <- "Public_Datasets/Sentinel_2/Merged_S2_Files"      # Top-level folder containing all CHELSA subfolders
output_dir  <- "Cropped_Projected/Sentinel_2"    # Where you want the cropped files

# --- 1. LOAD & PREPARE ---
# Get list of all .tif files recursively (looks inside all subfolders)
tif_files <- list.files(input_dir, pattern = "\\.tif$", full.names = TRUE)

print(paste("Found", length(tif_files), "files to process."))

# --- 2. BATCH PROCESS ---
for (f in tif_files) {
  
  # A. Open the raster (Lazy load - doesn't read into memory yet)
  r <- rast(f)
  
  # B. Project Vector to match Raster
  # CHELSA is usually WGS84 (EPSG:4326). We move the vector to the raster's CRS
  # to define the cutline correctly.
  study_area_proj <- st_transform(ecor, crs(r))
  
  # C. Crop and Mask
  # Crop: Shrinks the extent to the bounding box
  # Mask: Sets pixels outside the polygon to NA
  r_crop <- crop(r, study_area_proj)
  r_mask <- mask(r_crop, study_area_proj)
  
  # D. Reproject Raster to Target (NAD83)
  # 'bilinear' is essential for continuous climate data
  r_final <- project(r_mask, target_crs, method = "bilinear")
  
  # E. Save to new folder
  # Get original filename
  out_name <- basename(f)
  out_path <- file.path(output_dir, out_name)
  
  writeRaster(r_final, out_path, overwrite = TRUE)
  
  print(paste("Processed:", out_name))
}

print("Batch processing complete.")

# FIA DOMINANCE DATA ------------------------------------------------------------------
library(rFIA)
fia_dir <- '/Volumes/TOSHIBA EXT/Public_Datasets/FIA'
output_dir <- '/Volumes/Crucial X10/FIA'

# Download all state FIA data (ONLY DO THIS ONCE)
# options(timeout = 3600)
# getFIA(states = c("PA", "MD", "VA", "WV"), dir = fia_dir, common = TRUE)

# Load FIA Data
fia <- readFIA(dir = fia_dir, common = TRUE)

# Filter and Clip plots to Ridge and Valley Ecoregion
fia_67 <- clipFIA(fia, mask = ecor)
nrow(fia_67$PLOT) #6959 plots

# Write cropped dataset
writeFIA(fia_67, "/Volumes/TOSHIBA EXT/Cropped_Projected/FIA")

# Identify dominant species by Basal Area
# TPA calculates Trees per Acre and Basal Area per Acre
species_stats <- tpa(fia_67, bySpecies = TRUE)

# Calculate Importance Value (IV)
# IV = (Relative Density + Relative Dominance)/2 * 100
final_importance <- species_stats %>% 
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
  filter(Is_Dominant == TRUE)

print("Top Dominant Species Capturing 80% of Forest Structure:")
print(dominant_species[ , c("SCIENTIFIC_NAME", "Importance_Value", "Cumulative_IV")])

write.csv(dominant_species, '/Volumes/Crucial X10/FIA/Dominant_Trees_FIA.csv', row.names = FALSE)

# Species were classified into functional guilds following the pyrophilic/pyrophobic designations established by Thomas-Van Gundy and Nowacki (2013; GTR-NRS-123) for the Northeastern United States."

# P88 VALUES ---------------------------------
tree_traits <- readRDS('/Volumes/TOSHIBA EXT/Public_Datasets/GlobalTrees_Traits_Median.RDS')

dominant_species <- read.csv('/Volumes/Crucial X10/TREE FUNCTIONAL GROUPS/Dominant_Trees_FIA.csv')
dom_species <- unique(dominant_species$SCIENTIFIC_NAME)
dom_species <- c("Acer rubrum", "Quercus montana", "Quercus rubra", "Betula lenta", "Nyssa sylvatica", "Quercus alba", "Liriodendron tulipifera", "Acer saccharum", "Pinus strobus", "Prunus serotina", "Quercus velutina", "Quercus coccinea", "Carya glabra", "Fagus grandifolia", "Tsuga canadensis", "Pinus virginiana", "Sassafras albidum", "Acer pensylvanicum")

# Filter the dataset down to the species of interest
dom_tree_traits <- tree_traits %>% 
  filter(spec.name %in% dom_species) %>% 
  select(spec.name, P50, P88, rdmax)
write.csv(dom_tree_traits, '/Volumes/Crucial X10/TREE FUNCTIONAL GROUPS/dominant_tree_traits.csv', row.names = FALSE)

# Did manual dataset combining to create FUNCTIONAL_GUILDS_AND_HYDRAULIC_TRAITS.csv which has the functional group classification, reasons for classification, reference, P50, and P88. Additionally, updated nomenclature for Chestnut oak to Quercus montana


# gSSURGO CSV Stacking ----------------------------------------------------
library(tidyverse)
library(terra)
library(data.table)

# Load and Stack QGIS-exported files
soil_raster <- rast(file.path(gssurgo_dir, "gSSURGO_ROI.tif"))

comp_files <- c(
  "/Volumes/Crucial_X10/SSURGO/MD_component.csv",
  "/Volumes/Crucial_X10/SSURGO/PA_component.csv",
  "/Volumes/Crucial_X10/SSURGO/VA_component.csv",
  "/Volumes/Crucial_X10/SSURGO/WV_component.csv"
)

all_comp <- rbindlist(lapply(comp_files, fread), fill = TRUE)

chor_files <- c(
  "/Volumes/Crucial_X10/SSURGO/MD_chorizon.csv",
  "/Volumes/Crucial_X10/SSURGO/PA_chorizon.csv",
  "/Volumes/Crucial_X10/SSURGO/VA_chorizon.csv",
  "/Volumes/Crucial_X10/SSURGO/WV_chorizon.csv"
)


all_chor <- rbindlist(lapply(chor_files, fread), fill = TRUE)

muaggatt_files <- c(
  "/Volumes/Crucial_X10/SSURGO/MD_muaggatt.csv",
  "/Volumes/Crucial_X10/SSURGO/PA_muaggatt.csv",
  "/Volumes/Crucial_X10/SSURGO/VA_muaggatt.csv",
  "/Volumes/Crucial_X10/SSURGO/WV_muaggatt.csv"
)


all_muaggatt <- rbindlist(lapply(muaggatt_files, fread), fill = TRUE)

# Clean and Filter
setnames(all_comp, tolower(names(all_comp)))
setnames(all_chor, tolower(names(all_chor)))
setnames(all_muaggatt, tolower(names(all_muaggatt)))

# Identify MUKEYs present in ROI
mukey_freq <- freq(soil_raster)
active_mukeys <- mukey_freq$value
active_mukeys <- active_mukeys[!is.na(active_mukeys)]

# Keep only active MUKEYs in map
rv_comp <- all_comp[mukey %in% active_mukeys]
full_soil_data <- rv_comp[, .(mukey, cokey)] %>% 
  inner_join(all_chor[, .(cokey, claytotal_r, sandtotal_r, om_r, dbthirdbar_r)])

# Calculate Hydraulic Traits at mukey level

soil_lookup <- full_soil_data %>% 
  group_by(mukey) %>% 
  summarize(
    clay = mean(claytotal_r, na.rm = TRUE),
    sand = mean(sandtotal_r, na.rm = TRUE),
    om = mean(om_r, na.rm = TRUE),
    bd = mean(dbthirdbar_r, na.rm = TRUE),
    .groups = "drop"
  )

soil_lookup_clean <- soil_lookup %>%
  mutate(across(
    c(clay, sand, om, bd), 
    ~ ifelse(is.na(.), mean(., na.rm = TRUE), .)
  ))

soil_lookup_qgis <- soil_lookup %>%
  mutate(across(c(clay, sand, om, bd), ~ifelse(is.na(.), -999, .)))

write_csv(soil_lookup_qgis, file.path(gssurgo_dir, "qgis_soil_lookup.csv"))


# Tree Map ----------------------------------------------------------------

tm_raw <- rast("/Volumes/Crucial_X10/TreeMap/Data/TreeMap2022_CONUS.tif")

roi_proj <- st_transform(ecor, crs(tm_raw))

tm_roi <- mask(tm_raw, roi_proj)
tm_trim <- trim(tm_roi)
plot(tm_trim)

writeRaster(tm_trim, "../../02_Data/ch2-ecohydrology/TreeMap/TreeMap_ROI_NAD83.tif")
