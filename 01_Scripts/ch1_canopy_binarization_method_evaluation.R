#' @title Binarization Parameter Comprehensive Testing
#' @date 10-16-2026
#' @purpose Evaluate which combination of parameters (gamma, highlight clamping, zenith angle, thresholding method, zonal mode) performs best for the 2026 field dataset
#' @author Sarah Bomar

# 0. LIBRARIES AND CONFIGURATION ----
library(hemispheR)
library(terra)
library(dplyr)
library(here)
library(future.apply)

raw_dir <- here("02_Data/raw/ch1_canopy_images")
# randomly select 20 tif files for testing
set.seed(42)
benchmark_subset <- list.files(raw_dir, pattern = "\\.(tif|tiff)$", ignore.case = TRUE, full.names = TRUE) |> 
  sample(size = 20, replace = FALSE)

num_cores <- max(1, parallel::detectCores() - 2)
plan(multisession, workers = num_cores)
cat("Parallel execution initialized using", num_cores, "workers.\n")

# 1. DEFINE SCREENING PARAMETERS ----
#Descriptions available at https://imagej.net/plugins/auto-threshold
all_methods <- c(
  "IJDefault", "Huang", "Huang2", "Intermodes", "IsoData", 
  "Li", "MaxEntropy", "Mean", "MinErrorI", "Minimum", 
  "Moments", "Otsu", "Percentile", "RenyiEntropy", "Shanbhag", 
  "Triangle", "Yen"
)

# Linearization of the image is controlled by the gamma value. A gamma of 1.0 means no linearization, while a gamma of 2.2 applies a standard linearization to the image.
gamma_vals <- c(1.0, 2.2)
# Whether to clamp the highlights in the image to reduce the effect of extremely bright pixels
clamp_flags <- c(FALSE, TRUE)
# The maximum zenith angle to use in analysis to remove distorted edges. The
angle_limits <- c(60, 70, 75)
# Whether to threshold by zone or globally. Zonal thresholding can help account for uneven lighting accross the image.
zonal_modes <- c(TRUE, FALSE)

# 2. HIGHLIGHT CLAMPING FUNCTION ----
clamp_highlights <- function(img_raster, p = 0.98) {
  # Calculate the 98th percentile pixel value
  val_max <- as.numeric(terra::global(img_raster, fun = function(x), quantile(x), probs = p, na.rm = TRUE))[1,1])

  # Clamp (reassign pixels with values above the 98% quantile to the 98% quantile value)
  img_clamped <- img_raster
  img_clamped[img_clamped > val_max] <- val_max
  return(img_clamped)
}

# 3. ZENITH ANGLE MASKING FUNCTION ----
apply_zenith_mask <- function(img_raster, max_angle = 70, maxVZA = 90) {
  nc <- terra::ncol(img_raster)
  nr <- terra::nrow(img_raster)

  # Calculate 90-degree radius along the frame DIAGONAL (corner to center)
  rc_90 <- sqrt(nc^2 + nr^2) / 2

  # Radial distance threshold for the target angle (e.g., 70 degrees)
  r_cutoff <- rc_90 * (max_angle / maxVZA)

  # Pixel coordinate grids centered at (nc/2, nr/2)
  col_coords <- terra::init(img_raster, "col") - (nc / 2)
  row_coords <- terra::init(img_raster, "row") - (nr / 2)
  dist_raster <- sqrt(col_coords^2 + row_coords^2)

  # Mask out pixels beyond the angular cutoff radius
  img_masked <- img_raster
  img_masked[dist_raster > r_cutoff] <- NA
  return(img_masked)
}

# PARAMETER EVALUATION FUNCTION ----
run_comp_eval <- function(raw_path) {
  # Force single-threaded terra math operations to avoid conflicts with future.apply parallelization
  terraOptions(numThreads = 1)

  img_stem <- tools::file_path_sans_ext(basename(raw_path))
  results <- list()

  # Loop over Gamma (have to re-import the image)
  for (g in gamma_vals) {
    img_imported <- import_fisheye(raw_path, channel = 3, gamma = g, circular = FALSE)

    # Loop over Highlight Clamping Flags
    for (clamp in clamp_flags) {
      img_base <- if (clamp) clamp_highlights(imported, p = 0.98) else img_imported

      # Loop over Zenith Angle Limits
      for (limit in angle_limits) {
        img_masked <- apply_zenith_mask(img_base, max_angle = limit, maxVZA = 90)

        # Loop over Thresholding Methods
        for (m in all_methods) {
          # Loop over Zonal Mode
          for (z in zonal_modes) {
            z_label <- if(z) "Zonal" else "Global"

            # Execute binarization and capture error
            bin_out <- tryCatch({
              binarize_fisheye(img_masked, method = m, zonal = z)
            }, error = function(e) { NULL })


            if (is.null(bin_out)) {
              results[[length(results) + 1]] <- data.frame(
                Image = img_stem, Gamma = g, Clamped = clamp, Max_Angle = limit, Method = m, Zonal = z_label, Status = "Crashed", Gap_Fraction_Pct = NA, Failure_Flag = "Execution Error"
              )
            } else {
              # Calculate Gap Fraction within the valid masked area
              gap_pct <- as.numeric(terra::global(bin_out == 1, "mean", na.rm = TRUE)[1,1]) * 100

              # Flag unrealistic outcomes
              flag <- "OK"
              if (is.na(gap_pct)) {
                flag <- "NA Output"
              } else if (gap_pct < 0.1) {
                flag <- "Collapsed (Under-binarized)"
              } else if (gap_pct > 80.0) {
                flag <- "Blown Out (Over-binarized)"
              }

              results[[length(results) + 1]] <- data.frame(
                Image = img_stem, Gamma = g, Clamped = clamp, Max_Angle = limit, Method = m, Zonal = z_label, Status = "Success", Gap_Fraction_Pct = gap_pct, Failure_Flag = flag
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
cat("Starting parameter evaluation across", length(benchmark_subset), "images...\n")
benchmark_summary <- lapply(benchmark_subset, run_comp_eval, future.seed = TRUE)
benchmark_results <- do.call(rbind, benchmark_summary)

# Reset to sequential execution after parallel processing
plan(sequential)

# Combine all results into a single data frame
benchmark_results <- do.call(rbind, benchmark_summary)

# SAVE RESULTS ----
output_path <- here("02_Data/processed/ch1_canopy_images/binarization_methods_evaluation.csv")
write.csv(benchmark_results, output_path, row.names = FALSE)
cat("Parameter evaluation completed. Results saved to", output_path, "\n")

# Display top 15 most stable combinations
summary_rank <- benchmark_summary %>%
  group_by(Method, Mode, Gamma, Clamped, Max_Angle) %>%
  summarise(
    Success_Count = sum(Status == "Success" & Failure_Flag == "OK"),
    Crash_Count = sum(Status == "Crashed"),
    Failure_Count = sum(Failure_Flag != "OK"),
    Mean_Gap_Pct = round(mean(Gap_Fraction_Pct, na.rm = TRUE), 2),
    .groups = "drop"
  ) %>%
  arrange(desc(Success_Count), Failure_Count)

print(head(summary_rank, 15))