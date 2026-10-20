#' @title Binarization Parameter Comprehensive Testing
#' @date 10-16-2026
#' @purpose Evaluate which combination of parameters (gamma, highlight clamping, zenith angle, thresholding method, zonal mode) performs best for the 2026 field dataset
#' @author Sarah Bomar

# 0. LIBRARIES AND CONFIGURATION ----
library(hemispheR)
library(terra)
library(tidyverse)
library(here)
library(future.apply)

# test images selected for a variety of canopy openness and lighting conditions
raw_dir <- here("02_Data/raw/ch1_canopy_images/method_test_set")
benchmark_subset <- list.files(
  raw_dir,
  pattern = "\\.(tif|tiff)$",
  ignore.case = TRUE,
  full.names = TRUE
)

num_cores <- max(1, parallel::detectCores() - 5)
plan(multisession, workers = num_cores)
cat("Parallel execution initialized using", num_cores, "workers.\n")

# 1. DEFINE SCREENING PARAMETERS ----
#Descriptions available at https://imagej.net/plugins/auto-threshold
all_methods <- c(
  "IJDefault",
  "Huang",
  "Huang2",
  "Intermodes",
  "IsoData",
  "Li",
  "MaxEntropy",
  "Mean",
  "MinErrorI",
  "Minimum",
  "Moments",
  "Otsu",
  "Percentile",
  "RenyiEntropy",
  "Shanbhag",
  "Triangle",
  "Yen"
)

# Linearization of the image is controlled by the gamma value. A gamma of 1.0 means no linearization, while a gamma of 2.2 applies a standard linearization to the image.
gamma_vals <- c(1.0, 2.2)
# Whether to clamp the highlights in the image to reduce the effect of extremely bright pixels
clamp_flags <- c(FALSE, TRUE)
# The maximum zenith angle to use in analysis to remove distorted edges. The
angle_limits <- c(60, 70, 75)
# Whether to threshold by zone or globally. Zonal thresholding can help account for uneven lighting accross the image.
zonal_modes <- c(TRUE, FALSE)

# 2. HELPER: HIGHLIGHT CLAMPING FUNCTION ----
clamp_highlights <- function(img_raster, p = 0.98) {
  # Calculate the 98th percentile pixel value
  val_max <- as.numeric(terra::global(img_raster, fun = function(x) {
    quantile(x, probs = p, na.rm = TRUE)
  })[1, 1])

  # Clamp (reassign pixels with values above the 98% quantile to the 98% quantile value)
  img_clamped <- img_raster
  img_clamped[img_clamped > val_max] <- val_max
  return(img_clamped)
}

# 3. HELPER: ZENITH ANGLE MASKING FUNCTION ----
as_radians <- function(degrees) {
  return(degrees * (pi / 180))
}

standardize_landscape <- function(img_raster) {
  if (terra::nrow(img_raster) > terra::ncol(img_raster)) {
    img_raster <- terra::rotate(img_raster, 90)
  }
  img_raster <- terra::flip(img_raster, "vertical")
  return(img_raster)
}

apply_zenith_mask <- function(
  img_raster,
  projection = "equidistant",
  max_angle = 70,
  maxVZA = 90,
  dist_raster = NULL # pre-calculated distance raster to save computation time if available
) {
  nc <- terra::ncol(img_raster)
  nr <- terra::nrow(img_raster)

  # Calculate 90-degree radius along the frame DIAGONAL (corner to center)
  rc_90 <- sqrt(nc^2 + nr^2) / 2

  # Calculate physical radius based on the lens projection
  # ! WHERE DO THESE FORMULAS COME FROM? NEED TO DOCUMENT
  r_ratio <- switch(
    tolower(projection),
    "equidistant" = (max_angle / maxVZA),
    "stereographic" = tan(as_radians(max_angle / 2)) /
      tan(as_radians(maxVZA / 2)),
    "equisolid" = sin(as_radians(max_angle / 2)) / sin(as_radians(maxVZA / 2)),
    (max_angle / maxVZA) # Default to linear scaling if projection is unknown
  )

  r_cutoff <- rc_90 * r_ratio

  # Pixel coordinate grids centered at (nc/2, nr/2)
  if (is.null(dist_raster)) {
    col_coords <- terra::init(img_raster, "col") - (nc / 2)
    row_coords <- terra::init(img_raster, "row") - (nr / 2)
    dist_raster <- sqrt(col_coords^2 + row_coords^2)
  }

  # Mask out pixels beyond the angular cutoff radius
  img_masked <- img_raster
  img_masked[dist_raster > r_cutoff] <- NA
  return(img_masked)
}

# 4. MAIN: PARAMETER EVALUATION FUNCTION ----
run_comp_eval <- function(raw_path) {
  # Force single-threaded terra math operations to avoid conflicts with future.apply parallelization
  terraOptions(threads = 1)

  img_stem <- tools::file_path_sans_ext(basename(raw_path))
  results <- list()

  # 1. Cache imported rasters for each gamma value so we don't re-read the file repeatedly
  img_by_gamma <- lapply(
    gamma_vals,
    function(g, file) {
      img <- import_fisheye(file, channel = 3, gamma = g, circular = FALSE)
      standardize_landscape(img)
    },
    file = raw_path
  )

  # 2. Use the first gamma image to define raster geometry
  img_init <- img_by_gamma[[1]]
  nc <- terra::ncol(img_init)
  nr <- terra::nrow(img_init)

  # 3. Compute distance grid once per photo
  col_coords <- terra::init(img_init, "col") - (nc / 2)
  row_coords <- terra::init(img_init, "row") - (nr / 2)
  dist_grid <- sqrt(col_coords^2 + row_coords^2)

  # Loop over Gamma (have to re-import the image)
  for (g in gamma_vals) {
    img_imported <- img_by_gamma[[match(g, gamma_vals)]]

    # Loop over Highlight Clamping Flags
    for (clamp in clamp_flags) {
      img_base <- if (clamp) {
        clamp_highlights(img_imported, p = 0.98)
      } else {
        img_imported
      }

      # Loop over Zenith Angle Limits
      for (limit in angle_limits) {
        img_masked <- apply_zenith_mask(
          img_base,
          max_angle = limit,
          maxVZA = 90,
          projection = "stereographic",
          dist_raster = dist_grid
        )

        # Loop over Thresholding Methods
        for (m in all_methods) {
          # Loop over Zonal Mode
          for (z in zonal_modes) {
            z_label <- if (z) "Zonal" else "Global"

            # Execute binarization and capture error
            bin_out <- tryCatch(
              {
                binarize_fisheye(img_masked, method = m, zonal = z)
              },
              error = function(e) {
                NULL
              }
            )

            if (is.null(bin_out)) {
              results[[length(results) + 1]] <- data.frame(
                Image = img_stem,
                Gamma = g,
                Clamped = clamp,
                Max_Angle = limit,
                Method = m,
                Mode = z_label,
                Status = "Crashed",
                Gap_Fraction_Pct = NA,
                Failure_Flag = "Execution Error"
              )
            } else {
              gap_pct <- as.numeric(terra::global(
                bin_out == 1,
                "mean",
                na.rm = TRUE
              )[1, 1]) *
                100

              # Objective non-arbitrary boundary flags
              flag <- "OK"
              if (is.na(gap_pct)) {
                flag <- "NA Output"
              } else if (gap_pct == 0) {
                flag <- "Total Collapse (0% Sky)"
              } else if (gap_pct == 100) {
                flag <- "Total Blowout (100% Sky)"
              }

              results[[length(results) + 1]] <- data.frame(
                Image = img_stem,
                Gamma = g,
                Clamped = clamp,
                Max_Angle = limit,
                Method = m,
                Mode = z_label,
                Status = "Success",
                Gap_Fraction_Pct = round(gap_pct, 2),
                Failure_Flag = flag
              )
            }
          }
        }
      }
    }
  }
  # RAM Cleanup after each photo
  gc(verbose = FALSE)

  # Combine results into a single data frame
  results_df <- do.call(rbind, results)
  return(results_df)
}

# EXECUTE ON BENCHMARK PHOTO SUBSET ----
start_time <- Sys.time()
cat(
  "Starting parameter evaluation across",
  length(benchmark_subset),
  "images...\n"
)
benchmark_summary <- future_lapply(
  benchmark_subset,
  run_comp_eval,
  future.seed = TRUE
)
end_time <- Sys.time()
cat(
  "Parameter evaluation completed in",
  round(difftime(end_time, start_time, units = "mins"), 2),
  "minutes.\n"
)

# Reset to sequential execution after parallel processing
plan(sequential)
# Combine all results into a single data frame
benchmark_results <- do.call(rbind, benchmark_summary)

# SAVE RAW RESULTS ----
output_path <- here(
  "02_Data/processed/ch1_canopy_images/binarization_methods_evaluation.csv"
)
write.csv(benchmark_results, output_path, row.names = FALSE)
# add timestamp to the message
cat(
  "Parameter evaluation completed. Results saved to",
  output_path,
  "at",
  Sys.time(),
  "\n"
)

# EVALUATION/RANKING SUMMARY ----
# Calculate ensemble consensus median gap fraction for each image across all parameter combinations
# ! WHY ARE WE DOING THIS? WHAT DOES THIS TELL US? NEED TO DOCUMENT
consensus_per_image <- benchmark_results |>
  filter(Status == "Success") |>
  group_by(Image) |>
  summarize(
    Consensus_Gap_Fraction = median(Gap_Fraction_Pct, na.rm = TRUE),
    .groups = "drop"
  )

# Evaluate spearman correlation between each method's gap fraction and the consensus gap fraction
# ! WHY ARE WE DOING THIS? WHAT DOES THIS TELL US? NEED TO DOCUMENT
benchmark_with_consensus <- benchmark_results |>
  left_join(consensus_per_image, by = "Image")

summary_rank <- benchmark_with_consensus |>
  group_by(Method, Mode, Gamma, Clamped, Max_Angle) |>
  summarize(
    Total_Runs = n(),
    Success_Count = sum(Status == "Success" & Failure_Flag == "OK"),
    Crash_Count = sum(Status == "Crashed"),
    Failure_Count = sum(Failure_Flag != "OK"),
    Success_Rate_Pct = round(Success_Count / Total_Runs * 100, 1),
    Mean_Gap_Pct = round(
      mean(Gap_Fraction_Pct[Status == "Success"], na.rm = TRUE),
      2
    ),
    Spearman_rs = round(
      {
        v1 <- Gap_Fraction_Pct[Status == "Success"]
        v2 <- Consensus_Gap_Fraction[Status == "Success"]
        if (sum(complete.cases(v1, v2)) >= 2) {
          cor(v1, v2, method = "spearman", use = "complete.obs")
        } else {
          NA_real_
        }
      },
      3
    ),
    .groups = "drop"
  ) |>
  arrange(desc(Success_Rate_Pct), desc(Spearman_rs))

View(summary_rank)

write.csv(
  summary_rank,
  here("02_Data/processed/ch1_canopy_images/binarization_methods_summary.csv"),
  row.names = FALSE
)


# Marginal Main Effects Summary
cat("\n=== MARGINAL EFFECT OF PARAMETERS ON MEAN GAP FRACTION ===\n")
cat("Gamma Effect:\n")
print(
  benchmark_results %>%
    filter(Status == "Success") %>%
    group_by(Gamma) %>%
    summarise(Mean_Gap = mean(Gap_Fraction_Pct, na.rm = TRUE))
)

cat("\nClamping Effect:\n")
print(
  benchmark_results %>%
    filter(Status == "Success") %>%
    group_by(Clamped) %>%
    summarise(Mean_Gap = mean(Gap_Fraction_Pct, na.rm = TRUE))
)

cat("\nSpatial Mode Effect:\n")
print(
  benchmark_results %>%
    filter(Status == "Success") %>%
    group_by(Mode) %>%
    summarise(Mean_Gap = mean(Gap_Fraction_Pct, na.rm = TRUE))
)

# MANUAL THRESHOLDING
## Image Prep for thresholding in ImageJ

# Tried to do with global thresholding, but it did not work well. Going to export zenith rings and threshold

zonal_export_fiji <- function(image_path, max_angle = 70) {
  # load the blue channel with gamma 2.2 and force landscape orientation
  img_blue <- import_fisheye(
    image_path,
    channel = 3,
    gamma = 2.2,
    circular = FALSE
  ) |>
    standardize_landscape()

  # crop to the 70-degree stereographic circle
  img_masked <- apply_zenith_mask(
    img_blue,
    max_angle = max_angle,
    projection = "stereographic"
  )

  # Get centered pixel coordinates to draw quadrant slices
  nc <- terra::ncol(img_masked)
  nr <- terra::nrow(img_masked)
  col_coords <- terra::init(img_masked, "col") - (nc / 2)
  row_coords <- terra::init(img_masked, "row") - (nr / 2)

  # Slice masked image into 4 quadrants (matching binarize_fisheye(zonal = TRUE) methodology)
  q_ne <- img_masked
  q_ne[!(col_coords >= 0 & row_coords <= 0)] <- NA
  q_se <- img_masked
  q_se[!(col_coords >= 0 & row_coords > 0)] <- NA
  q_sw <- img_masked
  q_sw[!(col_coords < 0 & row_coords > 0)] <- NA
  q_nw <- img_masked
  q_nw[!(col_coords < 0 & row_coords <= 0)] <- NA

  # Combine into 4 slice stack and export for Fiji
  quad_stack <- rast(list(NE = q_ne, SE = q_se, SW = q_sw, NW = q_nw))
  stem <- tools::file_path_sans_ext(basename(image_path))
  out_path <- file.path(
    dirname(image_path),
    paste0(stem, "_quadrant_stack.tif")
  )

  writeRaster(quad_stack, out_path, overwrite = TRUE)
  cat("Exported 4 quadrant stack to", out_path, "\n")
}

manual_dir <- here(
  "02_Data/raw/ch1_canopy_images/method_test_set/manual thresholding"
)
file_list <- list.files(
  manual_dir,
  pattern = "\\Canopy.(tif|tiff)$",
  ignore.case = TRUE,
  full.names = TRUE
)

for (img_path in file_list) {
  zonal_export_fiji(img_path, max_angle = 70)
}

# Global Threshold manual thresholding version ----
#for (image_path in file_list) {
#  img_blue <- import_fisheye(
#    image_path,
#   channel = 3,
#    gamma = 2.2,
#    circular = FALSE
#  )
#  img_blue <- standardize_landscape(img_blue)

#  img_masked <- apply_zenith_mask(img_blue, max_angle = 70)
#  file_stem <- tools::file_path_sans_ext(basename(image_path))

#  writeRaster(
#    img_masked,
#    file.path(manual_dir, paste0(file_stem, "_manual_thresh.tif")),
#    overwrite = TRUE
#  )
#}

# Manual Threshold Values from Fiji
# Format: Photo Name, Q1 (NE), Q2 (SE), Q3 (SW), Q4 (NW)
manual_thresholds <- list(
  list(
    name = "Summer2026_DANS_U1-2-3_Canopy",
    thresholds = c(125, 130, 86, 106)
  ),
  list(
    name = "Summer2026_FINZ_B1-2-6_Canopy",
    thresholds = c(188, 135, 140, 160)
  ),
  list(
    name = "Summer2026_FTHI_B1-1-1_Canopy",
    thresholds = c(160, 155, 100, 79)
  ),
  list(name = "Summer2026_WARR_BG_22_Canopy", thresholds = c(22, 25, 35, 29)),
  list(name = "Summer2026_WARR_UG_2_Canopy", thresholds = c(25.5, 43, 31, 21))
)

# Calculate manual gap fractions (different from adding together fiji values for each quadrant because it counts all of the pixels in the zenith 70 degree mask)
manual_benchmarks <- lapply(manual_thresholds, function(item) {
  stack_path <- file.path(manual_dir, paste0(item$name, "_quadrant_stack.tif"))
  quad_stack <- rast(stack_path)

  total_sky_pixels <- 0
  total_valid_pixels <- 0

  for (i in 1:4) {
    # Sum sky pixels and valid pixels across each quadrant slice
    q <- quad_stack[[i]]

    sky_in_q <- terra::global(q > item$thresholds[i], "sum", na.rm = TRUE)[1, 1]
    valid_in_q <- terra::global(!is.na(q), "sum", na.rm = TRUE)[1, 1]

    total_sky_pixels <- total_sky_pixels + as.numeric(sky_in_q)
    total_valid_pixels <- total_valid_pixels + as.numeric(valid_in_q)
  }

  # Total pooled gap percentage across all 4 quadrants combined
  pooled_gap_pct <- if (total_valid_pixels > 0) {
    (total_sky_pixels / total_valid_pixels) * 100
  } else {
    NA_real_
  }

  data.frame(
    Image = item$name,
    Manual_Gap_Pct = round(pooled_gap_pct, 2)
  )
}) |>
  bind_rows()
print(manual_benchmarks)

# Compare manual benchmarks against automated ones
auto_results <- read.csv(here(
  "02_Data/processed/ch1_canopy_images/binarization_methods_evaluation.csv"
))

comparison <- auto_results |>
  select(Image, Method, Gamma, Clamped, Max_Angle, Mode, Gap_Fraction_Pct) |>
  inner_join(manual_benchmarks, by = "Image") |>
  mutate(Delta = round(Gap_Fraction_Pct - Manual_Gap_Pct, 2))

# View automatic relative to manual benchmark
summary_v_manual <- comparison |>
  group_by(Method, Mode) |>
  summarize(
    # positive = over-binarizing, negative = under-binarizing
    Mean_Bias = round(mean(Delta), 2),
    MAE = round(mean(abs(Delta)), 2),
    Correlation = round(cor(Gap_Fraction_Pct, Manual_Gap_Pct), 3)
  ) |>
  arrange(MAE)
print(summary_v_manual)

comparison <- auto_results %>%
  filter(Gamma == 2.2, Max_Angle == 70, Mode == "Zonal", Clamped == TRUE) %>%
  select(Image, Method, Gap_Fraction_Pct) %>%
  inner_join(manual_benchmarks, by = "Image") %>%
  mutate(Delta = round(Gap_Fraction_Pct - Manual_Gap_Pct, 2))

# View method bias relative to human benchmark
summary_vs_manual <- comparison %>%
  group_by(Method) %>%
  summarize(
    Mean_Bias = round(mean(Delta), 2), # Positive = over-binarizing, Negative = under-binarizing
    MAE = round(mean(abs(Delta)), 2), # Mean Absolute Error
    Correlation = round(cor(Gap_Fraction_Pct, Manual_Gap_Pct), 3)
  ) %>%
  arrange(MAE)

print(summary_vs_manual)
