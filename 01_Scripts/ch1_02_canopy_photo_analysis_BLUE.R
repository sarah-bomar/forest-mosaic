#' @title: CANOPY PHOTO ANALYSIS
#' @author Sarah Bomar
#' @description Light availability analysis on hemispherical canopy photos.
#' @equipment Vivitar 8mm f/3.5 fisheye lens on Nikon D60 (APS-C)

# 0. LIBRARIES AND CONFIGURATION ----
uvr::lock()

library(hemispheR)
library(terra)
library(autothresholdr)
library(future.apply)
library(dplyr)
library(here)

# Final selected settings from the benchmark evaluation.
selected_method <- "Intermodes"
selected_zonal <- FALSE
selected_gamma <- 1
selected_clamp <- TRUE
selected_max_angle <- 70

# Set directories & create output folders if necessary.
dir_raw <- here("02_Data/raw/ch1_canopy_images")
dir_binary <- here("02_Data/processed/ch1_canopy_images/binary_canopy")
dir_qc <- here("02_Data/processed/ch1_canopy_images/qc_canopy")
dir_output <- here("02_Data/processed/ch1_canopy_images/analysis_canopy")

# Only process the main raw canopy image set; do not recurse into subfolders.
raw_files <- list.files(
  dir_raw,
  pattern = "\\.(tif|tiff)$",
  ignore.case = TRUE,
  full.names = TRUE,
  recursive = FALSE
)

for (dir_path in c(dir_raw, dir_binary, dir_qc, dir_output)) {
  if (!dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE)
  }
}

# Record the thresholding method used for each binary image for reproducibility.
method_log_path <- file.path(dir_output, "thresholding_log.csv")

# Configure CPU for parallel processing.
num_cores <- max(1, future::availableCores() - 2)
plan(multisession, workers = num_cores)

# 1. HELPER FUNCTIONS ----
standardize_landscape <- function(img_raster) {
  if (terra::nrow(img_raster) > terra::ncol(img_raster)) {
    img_raster <- terra::t(img_raster)
  }
  img_raster <- terra::flip(img_raster, "vertical")
  return(img_raster)
}

clamp_highlights <- function(img_raster, p = 0.98) {
  val_max <- as.numeric(terra::global(img_raster, fun = function(x) {
    quantile(x, probs = p, na.rm = TRUE)
  })[1, 1])

  img_clamped <- img_raster
  img_clamped[img_clamped > val_max] <- val_max
  return(img_clamped)
}

as_radians <- function(degrees) {
  degrees * (pi / 180)
}

apply_zenith_mask <- function(
  img_raster,
  projection = "stereographic",
  max_angle = 70,
  maxVZA = 90,
  dist_raster = NULL
) {
  nc <- terra::ncol(img_raster)
  nr <- terra::nrow(img_raster)

  rc_90 <- sqrt(nc^2 + nr^2) / 2

  r_ratio <- switch(
    tolower(projection),
    "equidistant" = (max_angle / maxVZA),
    "stereographic" = tan(as_radians(max_angle / 2)) /
      tan(as_radians(maxVZA / 2)),
    "equisolid" = sin(as_radians(max_angle / 2)) / sin(as_radians(maxVZA / 2)),
    (max_angle / maxVZA)
  )

  r_cutoff <- rc_90 * r_ratio

  if (is.null(dist_raster)) {
    col_coords <- terra::init(img_raster, "col") - (nc / 2)
    row_coords <- terra::init(img_raster, "row") - (nr / 2)
    dist_raster <- sqrt(col_coords^2 + row_coords^2)
  }

  img_masked <- img_raster
  img_masked[dist_raster > r_cutoff] <- NA
  return(img_masked)
}

# 2. BINARY IMAGE GENERATION ----
binary_create <- function(file_path) {
  img_name <- basename(file_path)
  raw_stem <- tools::file_path_sans_ext(img_name)
  bin_path <- file.path(
    dir_binary,
    paste0(raw_stem, "_binary.tif")
  )

  if (file.exists(bin_path)) {
    existing_bin <- try(rast(bin_path), silent = TRUE)
    if (inherits(existing_bin, "try-error")) {
      warning(paste(
        "Removing unreadable binary raster for",
        img_name,
        "at",
        bin_path
      ))
      file.remove(bin_path)
    } else {
      existing_vals <- as.vector(existing_bin)
      if (sum(!is.na(existing_vals)) > 0) {
        return(NULL)
      }
      warning(paste(
        "Removing blank binary raster for",
        img_name,
        "at",
        bin_path
      ))
      file.remove(bin_path)
    }
  }

  tryCatch(
    {
      img_imported <- import_fisheye(
        filename = file_path,
        channel = 3,
        gamma = selected_gamma,
        circular = FALSE
      )

      img_prepped <- standardize_landscape(img_imported)

      if (selected_clamp) {
        img_prepped <- clamp_highlights(img_prepped, p = 0.98)
      }

      img_masked <- apply_zenith_mask(
        img_prepped,
        projection = "stereographic",
        max_angle = selected_max_angle,
        maxVZA = 90
      )

      img_bin <- tryCatch(
        {
          binarize_fisheye(
            img_masked,
            method = selected_method,
            zonal = selected_zonal
          )
        },
        error = function(e) NULL
      )

      if (is.null(img_bin) || inherits(img_bin, "try-error")) {
        img_bin <- tryCatch(
          {
            binarize_fisheye(
              img_masked,
              method = "Otsu",
              zonal = FALSE
            )
          },
          error = function(e) NULL
        )
      }

      if (is.null(img_bin) || inherits(img_bin, "try-error")) {
        stop(
          "Binary raster generation failed for both Intermodes and Otsu fallback."
        )
      }

      writeRaster(img_bin, bin_path, overwrite = TRUE)

      data.frame(
        image = img_name,
        method = selected_method,
        gamma = selected_gamma,
        clamped = selected_clamp,
        max_angle = selected_max_angle,
        zonal = selected_zonal,
        timestamp = as.character(Sys.time()),
        stringsAsFactors = FALSE
      )
    },
    error = function(e) {
      warning(paste("Binarization failed for", img_name, ":", e))
      NULL
    }
  )
}

# Execute binarization in parallel.
if (length(raw_files) == 0L) {
  stop(paste("No raw images found in", dir_raw))
}

message(paste(
  "Processing",
  length(raw_files),
  "raw images with selected settings..."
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

# 3. QUALITY CONTROL ----
qc_create <- function(file_path) {
  img_name <- basename(file_path)
  raw_stem <- sub("_binary$", "", tools::file_path_sans_ext(img_name))

  bin_path <- file.path(dir_binary, paste0(raw_stem, "_binary.tif"))
  qc_path <- file.path(
    dir_qc,
    paste0(
      raw_stem,
      "_",
      selected_method,
      "_zonal",
      selected_zonal,
      "_g",
      selected_gamma,
      "_clamp",
      selected_clamp,
      "_max",
      selected_max_angle,
      "_QC.png"
    )
  )

  raw_file <- list.files(
    dir_raw,
    pattern = paste0("^", raw_stem, "\\.(tif|tiff)$"),
    ignore.case = TRUE,
    full.names = TRUE
  )

  if (length(raw_file) == 0L) {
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

  bin_vals <- as.vector(rast(bin_path))
  if (sum(!is.na(bin_vals)) == 0L) {
    warning(paste(
      "QC skipped for",
      img_name,
      ": binary raster is empty or all-NA"
    ))
    return(FALSE)
  }

  tryCatch(
    {
      raw_img <- import_fisheye(
        filename = raw_file[1],
        channel = 3,
        gamma = selected_gamma,
        circular = FALSE
      )
      raw_img <- standardize_landscape(raw_img)

      bin_img <- rast(bin_path)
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

      bin_plot <- bin_img
      bin_plot[bin_plot == 0] <- NA

      png(
        filename = qc_path,
        width = ncol(raw_img),
        height = nrow(raw_img),
        res = 300
      )
      on.exit(dev.off(), add = TRUE)

      plot(
        raw_img,
        col = gray(seq(0, 1, length.out = 256)),
        main = paste(
          raw_stem,
          "|",
          selected_method,
          "| gamma =",
          selected_gamma,
          "| clamped =",
          selected_clamp,
          "| max angle =",
          selected_max_angle,
          "| zonal =",
          selected_zonal
        ),
        legend = FALSE
      )

      plot(
        bin_plot,
        col = rgb(1, 0, 0, alpha = 0.5),
        add = TRUE,
        legend = FALSE
      )

      TRUE
    },
    error = function(e) {
      warning(paste("QC failed for", img_name, ":", e))
      FALSE
    }
  )
}

# Execute QC in parallel.
bin_files <- list.files(
  dir_binary,
  pattern = "\\.(tif|tiff)$",
  ignore.case = TRUE,
  full.names = TRUE
)

if (length(bin_files) == 0L) {
  stop(paste("No binary images found in", dir_binary))
}

message(paste(
  "Processing",
  length(bin_files),
  "binary images for quality control..."
))
start_time <- Sys.time()
qc_results <- future_lapply(bin_files, qc_create, future.seed = TRUE)
message(paste(
  "QC processing completed in",
  round(difftime(Sys.time(), start_time, units = "mins"), 2),
  "mins."
))

plan(sequential)

# IMAGES THAT NEED TO BE REMOVED FROM ANALYSIS (LENS FLARE)
discard_list <- c(
  "Summer2026_WARR_B1-2-6_Canopy_binary",
  "Summer2026_DANS_BG_12_Canopy_binary",
  "Summer2026_FINZ_U1-2-1_Canopy_binary",
  "Summer2026_FINZ_U2-2-5_Canopy_binary",
  "Summer2026_WARR_BG_4_Canopy_binary"
)

# 4. ANALYSIS ----
