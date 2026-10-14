# CANOPY PHOTO ANALYSIS
# EQUIPMENT: Vivitar 8mm f/3.5 fisheye lens on Nikon D60 (APS-C)

# 1. Load Required Libraries ----
library(hemispheR)
library(terra)
library(autothresholdr)

# 2. Define File Paths ----
input_dir <- "02_Data/raw/ch1_canopy_images"
qc_dir <- "02_Data/processed/ch1_canopy_images/qc"
output_dir <- "02_Data/processed/ch1_canopy_images/output"

# Create output directories if they don't exist
dir.create(qc_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

# Get list of image files (tifs, case insensitive) in the input directory
image_files <- list.files(
    input_dir,
    pattern = "\\.(tiff|tif)$",
    ignore.case = TRUE,
    full.names = TRUE
)

message(paste("Found", length(image_files), "image files for processing."))

# 3. Process Canopy Images (one per plot) ----
process_canopy_image <- function(image_path, qc_export = TRUE) {
    img_name <- basename(image_path)
    message(paste("Processing:", img_name))

    tryCatch(
        {
            # Step 1: Load raster and compute blue-red difference index (BRDI)
            img_rgb <- rast(image_path)

            # Force Landscape Orientation
            if (nrow(img_rgb) < ncol(img_rgb)) {
                img_rgb <- trans(img_rgb)
            }

            # Keep track of the original dimensions
            cols <- ncol(img_rgb)
            rows <- nrow(img_rgb)

            # Calculate Blue-Red Difference Index (BRDI)
            blue_ch <- img_rgb[[3]]
            red_ch <- img_rgb[[1]]
            brdi <- blue_ch - red_ch
            brdi[brdi < 0] <- 0 # Set negative values to zero
            # Assign brdi to a temporary file for import into hemispheR
            temp_tif <- tempfile(fileext = ".tif")
            writeRaster(brdi, temp_tif, overwrite = TRUE)
            # Clean up the temporary file after use
            on.exit(if (file.exists(temp_tif)) unlink(temp_tif), add = TRUE)

            # Step 2: Import into hemispheR with linear gamma black-correlation and apply circular mask
            img_imported <- import_fisheye(
                filename = temp_tif,
                channel = 1,
                gamma = 2.2, #NEED TO FIGURE OUT WHERE THIS COMES FROM
                circular = TRUE,
                display = FALSE
            )

            # Step 3: Adaptive Zonal Binarization
            # # Splits hemisphere into zones to prevent global threshold bias on overexposed images
            img_bin <- tryCatch(
                {
                    binarize_fisheye(
                        img_imported,
                        method = "Minimum", #minimum: best for clear sky/canopy separation
                        zonal = TRUE,
                        display = FALSE
                    )
                },
                error = function(e) {
                    message(
                        "   --> Minimum threshold failed, trying IsoData..."
                    )
                    binarize_fisheye(
                        img_imported,
                        method = "IsoData", #isodata: single peak/noisy histograms
                        zonal = TRUE,
                        display = FALSE
                    )
                },
                error = function(e2) {
                    message("   --> IsoData threshold failed, trying Otsu...")
                    binarize_fisheye(
                        img_imported,
                        method = "Otsu", #otsu: standard variance-based global threshold
                        zonal = TRUE,
                        display = FALSE
                    )
                }
            )

            # Step 4: Optional Visual Quality Control Overlay Generation
            if (qc_export) {
                qc_file_path <- file.path(
                    qc_dir,
                    paste0("QC_", tools::file_path_sans_ext(img_name), ".png")
                )

                # Match resolution to original tiff dimensions
                png(
                    filename = qc_file_path,
                    width = cols,
                    height = rows,
                    units = "px",
                    res = 300
                )

                # Base plot: native grayscale blue channel
                plot(
                    img_imported,
                    col = gray.colors(256),
                    main = img_name,
                    legend = FALSE
                )
                dev.off()
            }

            # Step 5: Gap Fraction with Stereographic Lens Projection
            gf <- gapfrac_fisheye(
                img_bin,
                lens = "stereographic", # Matching the not completely hemispheric lens I used
            )

            # Step 6: Compute Final Canopy Metrics
            canopy_metrics <- canopy_fisheye(gf)

            # Structure output
            result_row <- data.frame(
                File = img_name,
                Width_px = cols,
                Height_px = rows,
                Canopy_Openness = canopy_metrics$canopy_openness,
                LAI = canopy_metrics$LAI,
                DIFN = canopy_metrics$DIFN,
                Status = "SUCCESS"
            )

            return(result_row)
        },
        error = function(e) {
            warning(paste("Error processing", img_name, ":", e$message))
            return(data.frame(
                File = img_name,
                Width_px = NA,
                Height_px = NA,
                Canopy_Openness = NA,
                LAI = NA,
                DIFN = NA,
                Status = paste("ERROR:", e$message)
            ))
        }
    )
}

# 7. Process All Images and Compile Results ----
results_list <- lapply(image_files, process_canopy_image, qc_export = TRUE)
summary_df <- do.call(rbind, results_list)

# Export final canopy metrics table
output_csv <- file.path(output_dir, "canopy_metrics_summary.csv")
write.csv(summary_df, output_csv, row.names = FALSE)

message("==========================================")
message(paste("Canopy metrics summary exported to:", output_csv))
message(paste("Review full res overlay images in:", qc_dir))
message("==========================================")

# QA/QC Protocol

# 1. Rapid Review: Open `qc/` folder
# 2. Flag Artifacts: Identify photos where transparent red bleeding occurs
# - Over backlit leaf clusters
# - Along starburst diffraction spikes
# 3. Mitigation: Apply Manual Masking for Flagged Images in R/ImageJ
