import os
import re
import geopandas as gpd
import requests

# ---------------------------------------------------------------------------
# CONFIGURATION
# ---------------------------------------------------------------------------
# 1. Path to your shapefile or vector file
shapefile_path = "02_Data/raw/ch1_sampling_extents/ch1_sampling_extents.shp"

# 2. Folder path where you want to save all the downloaded .tif files
output_directory = "02_Data/raw/ch1_dem_clips"

# 3. Field name in your shapefile containing site names
site_field_name = "Site"

# 4. Buffer around each site boundary in meters (adjust as needed)
buffer_meters = 0
# ---------------------------------------------------------------------------

# Create the output directory if it doesn't already exist
os.makedirs(output_directory, exist_ok=True)

# Load shapefile and reproject to Maryland State Plane Meters (EPSG:6487)
print("Loading shapefile...")
gdf = gpd.read_file(shapefile_path)
gdf_6487 = gdf.to_crs(epsg=6487)

# MD iMAP 1m DEM REST API URL (Meters)
url = "https://mdgeodata.md.gov/lidar/rest/services/Statewide/MD_statewide_dem_m/ImageServer/exportImage"

print(
    f"Found {len(gdf_6487)} sites. Downloading clips to: {output_directory}\n"
)

for idx, row in gdf_6487.iterrows():
    # Get raw site name from the 'Site' column
    raw_site_name = str(row[site_field_name])

    # Clean site name (replaces spaces and special characters with underscores for safe filenames)
    clean_site_name = re.sub(r"[^\w\-]", "_", raw_site_name)

    # Get bounding box of individual geometry + buffer
    xmin, ymin, xmax, ymax = row.geometry.bounds
    xmin -= buffer_meters
    ymin -= buffer_meters
    xmax += buffer_meters
    ymax += buffer_meters

    # Calculate exact 1-meter spatial grid dimensions
    width = int(round(xmax - xmin))
    height = int(round(ymax - ymin))

    # Define full file save path
    output_filepath = os.path.join(
        output_directory, f"dem_{clean_site_name}_1m.tif"
    )

    print(
        f"[{idx+1}/{len(gdf_6487)}] Fetching '{raw_site_name}' ({width}x{height}"
        " pixels)..."
    )

    # REST parameters enforcing EPSG:6487 and 32-bit single-band float
    params = {
        "bbox": f"{xmin},{ymin},{xmax},{ymax}",
        "bboxSR": 6487,
        "imageSR": 6487,
        "size": f"{width},{height}",
        "format": "tiff",
        "pixelType": "F32",  # Prevents 3-band RGB fallback
        "f": "image",
    }

    try:
        response = requests.get(url, params=params, timeout=60)
        if response.status_code == 200 and len(response.content) > 2000:
            with open(output_filepath, "wb") as f:
                f.write(response.content)
            print(f"   Successfully saved: {output_filepath}")
        else:
            print(
                f"   ERROR: Failed to download '{raw_site_name}'. (Status"
                f" code: {response.status_code})"
            )
    except Exception as e:
        print(f"   ERROR fetching '{raw_site_name}': {e}")

print("\nProcess finished! All DEM clips downloaded.")