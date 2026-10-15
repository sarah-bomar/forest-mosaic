#' @title: CANOPY PHOTO ANALYSIS
#' @author Sarah Bomar
#' @description Light availability analysis on hemispherical canopy photos.
#' @equipment Vivitar 8mm f/3.5 fisheye lens on Nikon D60 (APS-C)

# 0. LIBRARIES AND CONFIGURATION ----
library(hemispheR)
library(terra)
library(autothresholdr)
library(future.apply)
library(here)

# Set directories & create output folders if necessary
dir_raw <- here("02_Data/raw/ch1_canopy_images")
dir_brdi <- here("02_Data/processed/ch1_canopy_images/brdi_canopy")
dir_binary <- here("02_Data/processed/ch1_canopy_images/binary_canopy")
dir_qc <- here("02_Data/processed/ch1_canopy_images/qc_canopy")
dir_output <- here("02_Data/processed/ch1_canopy_images/analysis_canopy")

lapply(c(dir_brdi, dir_binary, dir_qc, dir_output), function(x) {
  if (!dir.exists(x)) {
    dir.create(x)
  }
})

# Configure CPU for parallel processing
num_cores <- future::availableCores() - 1
plan(multisession, workers = num_cores)

# 1. BLUE-RED DIFFERENCE INDEX (BRDI) GENERATION ----
# BRDI Paper (Nobis & Hunziker, 2005) and was meant for deep blue skies, not
# ! CHECK THIS REFERENCE
# Check Gamma using photo metadata
# Nikon D60
# Color Profile: Display P3 (from .NEF files being converted to .TIF)
# Gamma: 2.2 (Display P3 value)

brdi_create <- function(file_path) {
  img_name <- basename(file_path)
  brdi_path <- file.path(
    dir_brdi,
    paste0(tools::file_path_sans_ext(img_name), "_BRDI.tif")
  )

  # Skip file if already processed
  if (file.exists(brdi_path)) {
    message(paste("Skipping", img_name, "- already processed."))
    return(NULL)
  }
  tryCatch(
    {
      # Read raster
      img_rgb <- suppressWarnings(rast(file_path))

      # Set extent to avoid warnings during processing
      ext(img_rgb) <- ext(0, ncol(img_rgb), 0, nrow(img_rgb))

      # Force landscape orientation (width > height)
      if (ncol(img_rgb) < nrow(img_rgb)) {
        img_rgb <- trans(img_rgb)
      }

      # Channel Extraction, Normalization, and Linearization
      ## Standard digital cameras save pixel brightness as integers ranging from 0 (black) to 255 (max saturation). Dividing by 255 normalizes values to a 0-1 range.
      ## Consumer digital cameras apply a curve to compress highlights and stretch mid-tones/shadows to make the picture look nicer to the human eye. For analysis, the camera's built in gamma curve has to be reversed to get the linear radiance, which is directly proportional to the actual light intensity hitting the sensor.
      # ! CHANGE DEPENDING ON CAMERA USED
      blue_lin <- (img_rgb[[3]] / 255)^2.2
      red_lin <- (img_rgb[[1]] / 255)^2.2

      # Compute Blue-Red Difference Index (BRDI)
      brdi <- blue_lin - red_lin
      # Set any negative values to 0 (no light)
      brdi[brdi < 0] <- 0

      # Save intermediate BRDI raster
      writeRaster(brdi, brdi_path, overwrite = TRUE)
      return(TRUE)
    },
    error = function(e) {
      message(paste("Phase 1: Error processing", img_name, ":", e))
      return(FALSE)
    }
  )
}

# Process all images in parallel
raw_files <- list.files(
  dir_raw,
  pattern = "\\.(tif|tiff)$",
  ignore.case = TRUE,
  full.names = TRUE
)
message(paste("Processing", length(raw_files), "raw images for BRDI..."))

start_time <- Sys.time()
# Future seed ensures reproducibility of random number generation in parallel processing
future_lapply(raw_files, brdi_create, future.seed = TRUE)
message(paste(
  "BRDI processing completed in",
  round(difftime(Sys.time(), start_time, units = "mins"), 2),
  "mins."
))

# 2. BINARY IMAGE GENERATION ----
binary_create <- function(file_path) {
  img_name <- basename(file_path)
  raw_stem <- sub("_BRDI$", "", tools::file_path_sans_ext(img_name))

  bin_path <- file.path(dir_binary, paste0(raw_stem, "_binary.tif"))

  img_imported <- import_fisheye(
    filename = file_path,
    # channel is 1 because BRDI is a single-band raster
    channel = 1,
    # gamma is 1 because we already linearized the image in the previous step
    gamma = 1,
    # circular is false because the fisheye lens used is a full-frame diagonal fisheye
    # ! CHANGE DEPENDING ON LENS USED
    circular = FALSE,
  )

  img_bin <- tryCatch(
    {
      binarize_fisheye(img_imported, method = "Minimum", zonal = TRUE)
    },
    error = function(e1) {
      tryCatch(
        {
          binarize_fisheye(img_imported, method = "IsoData", zonal = TRUE)
        },
        error = function(e2) {
          binarize_fisheye(img_imported, method = "Otsu", zonal = TRUE)
        }
      )
    }
  )

  # Save binary raster (1 = Sky, 0 = Canopy)
  if (is.null(img_bin) || inherits(img_bin, "try-error")) {
    return(FALSE)
  }
  writeRaster(img_bin, bin_path, overwrite = TRUE)
  return(TRUE)
}

brdi_files <- list.files(
  dir_brdi,
  pattern = "\\.(tif|tiff)$",
  ignore.case = TRUE,
  full.names = TRUE
)

message(paste(
  "Processing",
  length(brdi_files),
  "BRDI images for binarization..."
))
start_time <- Sys.time()
future_lapply(brdi_files, binary_create, future.seed = TRUE)
message(paste(
  "Binarization completed in",
  round(difftime(Sys.time(), start_time, units = "mins"), 2),
  "mins."
))


# Adaptive zonal binarization
# ! CHECK THE SOURCES FOR THESE STATEMENTS/METHODS
## Using zonal thresholding to minimize the impact of uneven lighting
## This approach helps to account for variations in lighting conditions across the image, which can affect the accuracy of the binarization process.

## Thresholding Algorithms: Minimum -> IsoData -> Otsu
## Minimum: Generates smoothed histogram of pixel values for a ring. Finds the minimum point between the two peaks of the histogram and uses that as the threshold value for that ring. (Chianucci & Macek, 2023??)
## IsoData: Iteratively picks a threshold, splits the pixels into two groups, calculates the mean of each group, and then picks a new threshold as the average of the two means. Repeats until convergence. (Ridler & Calvard, 1978??); used when ring's histogram doesn't have a clear minimum between two peaks
## Otsu: Calculates variance between two pixel classes for every possible threshold and then maximizes inter-class variance; used when histogram is unimodal or noisy (Otsu, 1979??)

# Execute binarization in parallel
brdi_files <- list.files(
  dir_brdi,
  pattern = "\\.(tif|tiff)$",
  ignore.case = TRUE,
  full.names = TRUE
)
message(paste(
  "Processing",
  length(brdi_files),
  "BRDI images for binarization ..."
))

start_time <- Sys.time()
future_lapply(brdi_files, binary_create, future.seed = TRUE)
message(paste(
  "Binarization completed in",
  round(difftime(Sys.time(), start_time, units = "mins"), 2),
  "mins."
))

# 3. QUALITY CONTROL ----

# STEP 1. Visual Audit
## Open the QC folder and visually inspect the overlay images for any obvious errors in the binarization process. Look for areas where the canopy is misclassified as sky or vice versa.

## STEP 2: Evaluation Criteria:
### IDEAL BINARIZATION: Red cleanly fills sky gaps large and small, vegetation remains uncolored (accurate gap fraction estimates)
### UNDER-BINARIZED (TOO DARK): Clear areas or gaps in canopy are missing red highlights (underestimation of gap fraction)
### OVER-BINARIZED (TOO LIGHT): Red bleeds into canopy areas (overestimation of gap fraction)

## STEP 3: ACTION ON IMAGES
qc_create <- function(file_path) {
  # pull out the file path and name of the binary image
  img_name <- basename(file_path)
  raw_stem <- sub("_binary$", "", tools::file_path_sans_ext(img_name))

  # set input and output paths
  bin_path <- file.path(dir_binary, paste0(raw_stem, "_binary.tif"))
  qc_path <- file.path(dir_qc, paste0(raw_stem, "_QC.png"))

  # raw images file name list for grayscale background
  raw_file <- list.files(
    dir_raw,
    pattern = paste0("^", raw_stem, "\\.(tif|tiff)$"),
    ignore.case = TRUE,
    full.names = TRUE
  )

  if (length(raw_file) == 0) {
    warning(paste(
      "QC skipped for",
      img_name,
      ": no matching raw image found in",
      dir_raw
    ))
    return(FALSE)
  }

  if (!file.exists(bin_path)) {
    warning(paste(
      "QC skipped for",
      img_name,
      ": binary raster not found at",
      bin_path
    ))
    return(FALSE)
  }

  tryCatch(
    {
      # Load blue channel of the raw image for grayscale background
      # The blue channel is used because it is less affected by vegetation reflectance and provides better contrast for canopy gaps.
      raw_img <- suppressWarnings(rast(raw_file[1]))[[3]]

      if (nlyr(raw_img) < 1) {
        stop("Raw image could not be loaded.")
      }

      # Get rid of unknown extent warnings by setting extent to match the number of rows and columns
      terra::ext(raw_img) <- ext(0, ncol(raw_img), 0, nrow(raw_img))

      # Force landscape orientation (width > height)
      if (ncol(raw_img) < nrow(raw_img)) {
        raw_img <- trans(raw_img)
      }

      # Turn all zeros to NA in binary raster for plotting
      bin_img <- suppressWarnings(rast(paste0(bin_path)))
      bin_img[bin_img == 0] <- NA

      # generate qc png
      png(
        filename = qc_path,
        width = ncol(raw_img),
        height = nrow(raw_img),
        res = 300
      )

      # The raw images must be normalized before plotting so that the grayscale values are visible instead of saturating to white.
      plot(
        raw_img,
        col = gray(seq(0, 1, length.out = 256)),
        main = raw_stem,
        legend = FALSE
      )

      plot(
        bin_img,
        col = rgb(1, 0, 0, alpha = 0.5),
        add = TRUE,
        legend = FALSE
      )

      dev.off()
    },
    error = function(e) {
      warning(paste("QC failed for", img_name, ":", e))
      return(FALSE)
    }
  )
}

# Execute QC in parallel
bin_files <- list.files(
  dir_binary,
  pattern = "\\.(tif|tiff)$",
  ignore.case = TRUE,
  full.names = TRUE
)

message(paste(
  "Processing",
  length(bin_files),
  "Binary images for quality control ..."
))

start_time <- Sys.time()
future_lapply(bin_files, qc_create, future.seed = TRUE)
message(paste(
  "QC processing completed in",
  round(difftime(Sys.time(), start_time, units = "mins"), 2),
  "mins."
))

# Acceptable Noise (KEEP)
## Localized Vignette: A single outer zenith ring thresholded too dark from lens falloff

# LOCALIZED FLARE (CREATE CUSTOM MASK)
## patch/spike covering < 30% of the image

# Unusable (DISCARD)
## washed out patch covering > 30% of the image or in the zenith center

## THEN: MOVE ON TO NEXT STEP IN SCRIPT: CANOPY METRICS
