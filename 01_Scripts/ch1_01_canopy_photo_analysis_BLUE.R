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
selected_zonal <- TRUE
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
num_cores <- max(1, future::availableCores() - 4)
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

# IMAGES THAT NEED TO BE REMOVED FROM ANALYSIS STEP (LENS FLARE)
discard_list <- c(
  "Summer2026_WARR_B1-2-6_Canopy_binary",
  "Summer2026_DANS_BG_12_Canopy_binary",
  "Summer2026_FINZ_U1-2-1_Canopy_binary",
  "Summer2026_FINZ_U2-2-5_Canopy_binary",
  "Summer2026_WARR_BG_4_Canopy_binary",
  "Summer2026_SHCP_B1-2-5_Canopy_D_binary",
  "Summer2026_SHCP_U1-1-6_Canopy_C_binary"
)

# 4. ANALYSIS ----
# Get all binarized raster files
bin_files <- list.files(
  dir_binary,
  pattern = "\\.(tif|tiff)$",
  ignore.case = TRUE,
  full.names = TRUE
)

# 1. Filter out discarded photos
valid_bin_files <- bin_files[
  !sapply(bin_files, function(f) {
    raw_stem <- sub("_binary$", "", tools::file_path_sans_ext(basename(f)))
    raw_stem %in% discard_list
  })
]

# 2. Extract plot location IDs from all photos, including SHCP photos (4 photos per plot)
file_info <- data.frame(
  file_path = valid_bin_files,
  raw_stem = sub(
    "_binary$",
    "",
    tools::file_path_sans_ext(basename(valid_bin_files))
  ),
  stringsAsFactors = FALSE,
) |>
  mutate(location_id = sub("_[A-Da-d]$", "", raw_stem))

unique_locations <- unique(file_info$location_id)

message(paste(
  "Processing plot-level canopy structure for",
  length(unique_locations),
  "plots across",
  nrow(file_info),
  "photos..."
))

## 3. Processing Function ----
process_location_structure <- function(loc_id) {
  terraOptions(threads = 1)

  loc_files <- file_info |> filter(location_id == loc_id) |> pull(file_path)
  loc_stems <- file_info |> filter(location_id == loc_id) |> pull(raw_stem)

  tryCatch(
    {
      # compute gap fractions for each photo in plot
      gap_objs <- lapply(loc_files, function(f) {
        tryCatch(
          {
            gapfrac_fisheye(
              rast(f),
              maxVZA = selected_max_angle,
              lens = "stereographic",
              nrings = 7,
              nseg = 8
            )
          },
          error = function(e) NULL
        )
      })

      gap_objs <- Filter(Negate(is.null), gap_objs)

      if (length(gap_objs) == 0L) {
        stop("No valid gap fractions could be computed for this plot.")
      }

      # Average gap-fraction profiles across photos within a plot.
      # hemispheR::gapfrac_fisheye() returns a data.frame with one row per zenith
      # ring and one set of GF columns per photo, so the pooling must happen by
      # ring and gap-fraction column, not by a nonexistent P0 vector.
      avg_gap_obj <- gap_objs[[1]]
      if (length(gap_objs) > 1L) {
        gf_cols <- names(avg_gap_obj)[grepl("^GF", names(avg_gap_obj))]
        avg_gap_obj <- avg_gap_obj[, c("ring", gf_cols), drop = FALSE]

        for (col in gf_cols) {
          avg_gap_obj[[col]] <- rowMeans(
            sapply(gap_objs, function(g) g[[col]]),
            na.rm = TRUE
          )
        }
      }

      avg_gap_obj$id <- loc_id
      avg_gap_obj$lens <- gap_objs[[1]]$lens[1]
      avg_gap_obj$circ <- gap_objs[[1]]$circ[1]
      avg_gap_obj$channel <- "3"
      avg_gap_obj$stretch <- "FALSE"
      avg_gap_obj$gamma <- as.character(selected_gamma)
      avg_gap_obj$zonal <- as.character(selected_zonal)
      avg_gap_obj$method <- selected_method
      avg_gap_obj$thd <- gap_objs[[1]]$thd[1]

      # invert canopy structure from the averaged gap-fraction profile
      canopy_res <- as.data.frame(canopy_fisheye(avg_gap_obj))

      # Attach metadata
      canopy_res$channel <- 3
      canopy_res$stretch <- FALSE
      canopy_res$gamma <- selected_gamma
      canopy_res$zonal <- selected_zonal
      canopy_res$method <- selected_method

      # Attach location mapping
      canopy_res$location_id <- loc_id
      canopy_res$n_photos_pooled <- length(gap_objs)
      canopy_res$photos_included <- paste(loc_stems, collapse = ", ")

      canopy_res <- canopy_res |>
        select(location_id, n_photos_pooled, photos_included, everything()) |>
        mutate(across(where(is.numeric), ~ round(.x, 4)))

      return(canopy_res)
    },
    error = function(e) {
      warning(paste(
        "Plot-level analysis failed for location: ",
        loc_id,
        "-",
        e
      ))
      return(NULL)
    }
  )
}

## Execute Analysis ----
plan(multisession, workers = num_cores)
start_time <- Sys.time()
location_summary_list <- future_lapply(
  unique_locations,
  process_location_structure,
  future.seed = TRUE
)
master_location_summary <- bind_rows(location_summary_list)

message(paste(
  "Plot-level canopy analysis completed in",
  round(difftime(Sys.time(), start_time, units = "mins"), 2),
  "mins"
))
plan(sequential)

# Save canopy dataset
master_output_path <- file.path(
  dir_output,
  "canopy_metrics_location_summary.csv"
)
write.csv(master_location_summary, master_output_path, row.names = FALSE)

# 5. APPEND TO MASTER DATA SHEET
master_path <- here("02_Data/processed/ch1_2026_dem_fuel_ground.csv")
master <- read.csv(master_path, stringsAsFactors = FALSE)
canopy_analysis <- master_location_summary |>
  select(location_id, Le, L, LX, LXG1, LXG2, DIFN, MTA.ell, x, thd) |>
  # Remove "Summer2026_" and "_Canopy" from location_id to match master dataset and rename column to Plot_ID for joining
  mutate(location_id = sub("^Summer2026_", "", location_id)) |>
  mutate(location_id = sub("_Canopy$", "", location_id)) |>
  rename(Plot_ID = location_id)

# join canopy analysis to master dataset
master_updated <- master |>
  left_join(canopy_analysis, by = "Plot_ID") |>
  # get rid of uneccessary columns from DEM & Field data
  select(
    -c(
      "cng_meters",
      "fid",
      "layer",
      "path",
      "geometry",
      "Site",
      "Subsite",
      "Transect",
      "Quadrat"
    )
  ) |>
  rename(field_slope = Slope)
output_path <- here("02_Data/processed/ch1_field_master.csv")
write.csv(master_updated, master_path, row.names = FALSE)
