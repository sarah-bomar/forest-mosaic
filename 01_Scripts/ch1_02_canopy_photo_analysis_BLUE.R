#' @title: CANOPY PHOTO ANALYSIS
#' @author Sarah Bomar
#' @description Light availability analysis on hemispherical canopy photos.
#' @equipment Vivitar 8mm f/3.5 fisheye lens on Nikon D60 (APS-C)

# 0. LIBRARIES AND CONFIGURATION ----
library(hemispheR)
library(terra)
library(autothresholdr)
library(future.apply)
library(dplyr)
library(here)

# Set directories & create output folders if necessary
dir_raw <- here("02_Data/raw/ch1_canopy_images")
dir_binary <- here("02_Data/processed/ch1_canopy_images/binary_canopy")
dir_qc <- here("02_Data/processed/ch1_canopy_images/qc_canopy")
dir_output <- here("02_Data/processed/ch1_canopy_images/analysis_canopy")

lapply(c(dir_blue, dir_binary, dir_qc, dir_output), function(x) {
  if (!dir.exists(x)) {
    dir.create(x)
  }
})

# Record the thresholding method used for each binary image for reproducibility.
method_log_path <- file.path(dir_output, "thresholding_log.csv")

# Configure CPU for parallel processing
num_cores <- future::availableCores() - 2
plan(multisession, workers = num_cores)

# 2. BINARY IMAGE GENERATION ----
binary_create <- function(file_path) {
  img_name <- basename(file_path)
  bin_path <- file.path(
    dir_binary,
    paste0(tools::file_path_sans_ext(img_name), "_binary.tif")
  )

  img_imported <- import_fisheye(
    filename = file_path,
    # channel is 1 because blue is a single-band raster
    channel = 3,
    # gamma is 1 because we already linearized the image in the previous step
    gamma = 2.2,
    # circular is false because the fisheye lens used is a full-frame diagonal fisheye
    # ! CHANGE DEPENDING ON LENS USED
    circular = FALSE,
  )

  method_used <- NA_character_
  img_bin <- tryCatch(
    {
      method_used <- "Minimum"
      binarize_fisheye(img_imported, method = "Minimum", zonal = TRUE)
    },
    error = function(e1) {
      tryCatch(
        {
          method_used <- "IsoData"
          binarize_fisheye(img_imported, method = "IsoData", zonal = TRUE)
        },
        error = function(e2) {
          method_used <<- "Otsu"
          binarize_fisheye(img_imported, method = "Otsu", zonal = TRUE)
        }
      )
    }
  )

  # Save binary raster (1 = Sky, 0 = Canopy)
  if (is.null(img_bin) || inherits(img_bin, "try-error")) {
    return(NULL)
  }

  writeRaster(img_bin, bin_path, overwrite = TRUE)

  data.frame(
    image = img_name,
    method = method_used,
    zonal = TRUE,
    timestamp = as.character(Sys.time()),
    stringsAsFactors = FALSE
  )
}

# Execute binarization in parallel
raw_files <- list.files(
  dir_raw,
  pattern = "\\.(tif|tiff)$",
  ignore.case = TRUE,
  full.names = TRUE
)
message(paste(
  "Processing",
  length(raw_files),
  "raw images for binarization ..."
))

start_time <- Sys.time()
method_log <- future_lapply(raw_files, binary_create, future.seed = TRUE)
method_log <- dplyr::bind_rows(method_log)
write.csv(method_log, file = method_log_path, row.names = FALSE)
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
  qc_path <- file.path(dir_qc, paste0(raw_stem, "_blue_QC.png"))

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

      # Load the binary raster and standardize both rasters to the same orientation
      bin_img <- suppressWarnings(rast(bin_path))

      # Force landscape orientation (width > height) on both rasters so overlays align.
      if (ncol(raw_img) < nrow(raw_img)) {
        raw_img <- trans(raw_img)
        bin_img <- trans(bin_img)
      }

      # Get rid of unknown extent warnings by setting extent to match the number of rows and columns.
      terra::ext(raw_img) <- ext(0, ncol(raw_img), 0, nrow(raw_img))
      terra::ext(bin_img) <- ext(0, ncol(bin_img), 0, nrow(bin_img))

      if (nrow(raw_img) != nrow(bin_img) || ncol(raw_img) != ncol(bin_img)) {
        stop(
          sprintf(
            "QC orientation mismatch: raw (%sx%s) vs binary (%sx%s)",
            nrow(raw_img),
            ncol(raw_img),
            nrow(bin_img),
            ncol(bin_img)
          )
        )
      }

      # Turn all zeros to NA in binary raster for plotting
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
