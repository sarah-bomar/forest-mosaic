

import importlib
import ssl
import urllib.request

urllib.request = importlib.reload(urllib.request)
ssl._create_default_https_context = ssl._create_unverified_context
_original_urlopen = urllib.request.urlopen


def _urlopen_unverified(*args, **kwargs):
    if "context" not in kwargs:
        kwargs["context"] = ssl._create_unverified_context()
    return _original_urlopen(*args, **kwargs)


urllib.request.urlopen = _urlopen_unverified

import glob
import os
import geopandas as gpd
import numpy as np
import pandas as pd
import rasterio
from whitebox import WhiteboxTools

wbt = WhiteboxTools()
wbt.set_verbose_mode(False)

# ---------------------------------------------------------------------------
# PATHS - Update these to match your machine!
# ---------------------------------------------------------------------------
dem_folder = "02_Data/raw/ch1_dem_clips"
points_path = "02_Data/raw/ch1_all_sampling_points/ch1_all_sampling_points.shp"
output_csv = "02_Data/processed/ch1_dem_derived_metrics.csv"
# ---------------------------------------------------------------------------

# Load points and project to EPSG:6487
points = gpd.read_file(points_path).to_crs(epsg=6487)
extracted_data = []

# Get list of base DEM files
dem_files = [
    f
    for f in glob.glob(os.path.join(dem_folder, "*.tif"))
    if not any(
        x in f
        for x in [
            "_slope",
            "_aspect",
            "_trasp",
            "_tpi",
            "_twi",
            "_breached",
            "_sca",
        ]
    )
]

dem_work_dir = os.path.abspath(dem_folder)
wbt.set_working_dir(dem_work_dir)

for dem_path in dem_files:
    dem_path = os.path.abspath(dem_path)
    dem_name = os.path.basename(dem_path)
    site_prefix = os.path.splitext(dem_name)[0]
    print(f"Processing {dem_name}...")

    slope_name = f"{site_prefix}_slope.tif"
    aspect_name = f"{site_prefix}_aspect.tif"
    trasp_name = f"{site_prefix}_trasp.tif"
    tpi_name = f"{site_prefix}_tpi.tif"
    breached_name = f"{site_prefix}_breached.tif"
    sca_name = f"{site_prefix}_sca.tif"
    twi_name = f"{site_prefix}_twi.tif"

    slope_path = os.path.join(dem_work_dir, slope_name)
    aspect_path = os.path.join(dem_work_dir, aspect_name)
    trasp_path = os.path.join(dem_work_dir, trasp_name)
    tpi_path = os.path.join(dem_work_dir, tpi_name)
    breached_path = os.path.join(dem_work_dir, breached_name)
    sca_path = os.path.join(dem_work_dir, sca_name)
    twi_path = os.path.join(dem_work_dir, twi_name)

    # 1. Slope & Aspect
    wbt.slope(dem_name, slope_name, units="degrees")
    wbt.aspect(dem_name, aspect_name)

    if not os.path.exists(aspect_path):
        raise FileNotFoundError(
            f"Whitebox did not create expected aspect raster: {aspect_path}"
        )

    # 2. Transformed Aspect (TRASP)
    with rasterio.open(aspect_path) as src:
        aspect_arr = src.read(1)
        prof = src.profile.copy()
        aspect_rad = np.radians(np.where(aspect_arr < 0, 0, aspect_arr))
        trasp_arr = (1 - np.cos(aspect_rad - np.radians(30))) / 2.0
        prof.update(dtype=rasterio.float32)
        with rasterio.open(trasp_path, "w", **prof) as dst:
            dst.write(trasp_arr.astype(rasterio.float32), 1)

    # 3. Topographic Position Index (TPI - 15m window)
    wbt.relative_topographic_position(dem_name, tpi_name, filterx=15, filtery=15)

    # 4. Topographic Wetness Index (TWI)
    wbt.breach_depressions_least_cost(dem_name, breached_name, dist=10)
    wbt.d_inf_flow_accumulation(breached_name, sca_name, log=False)
    wbt.wetness_index(sca_name, slope_name, twi_name)

    # Extract to points
    rasters = {
        "elevation": dem_path,
        "slope_deg": slope_path,
        "trasp": trasp_path,
        "tpi": tpi_path,
        "twi": twi_path,
    }

    with rasterio.open(dem_path) as src:
        bounds = src.bounds
        pts_subset = points.cx[
            bounds.left : bounds.right, bounds.bottom : bounds.top
        ].copy()

        if len(pts_subset) > 0:
            for var_name, r_path in rasters.items():
                with rasterio.open(r_path) as r_src:
                    coords = [
                        (g.x, g.y)
                        for g in pts_subset.geometry.representative_point()
                    ]
                    pts_subset[var_name] = [v[0] for v in r_src.sample(coords)]
            extracted_data.append(pts_subset)

if extracted_data:
    final_gdf = pd.concat(extracted_data, ignore_index=True)
    pd.DataFrame(final_gdf.drop(columns="geometry")).to_csv(
        output_csv, index=False
    )
    print(f"\nDone! CSV saved to: {output_csv}")

    # merge by plot_id with "02_Data/processed/ch1_2026_fuel_groundcover.csv"
    fuel_gndcrv_df = pd.read_csv("02_Data/processed/ch1_2026_fuel_groundcover.csv")
    merged_df = pd.merge(final_gdf, fuel_gndcrv_df, on="Plot_ID", how="left")
    merged_df.to_csv("02_Data/processed/ch1_2026_dem_fuel_ground.csv", index=False)
