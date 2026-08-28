"""Compute per-image vegetation indices for warped quadrat photos.

This script scans `warped_images/`, calculates image-level summaries for each file,
and writes a CSV table to `quadrat_data/warped_image_indices.csv`.

Important note:
- VARI, ExG, ExR, and CIVE are defined for RGB images.
- NDVI and GNDVI require an NIR band. For standard RGB warped quadrat images,
  these will be written as NA (missing).
- If a 4-band image is supplied and the 4th band is NIR, NDVI/GNDVI will be
  calculated from that band.

Binary vegetation presence/absence is derived from a simple ExG threshold rule:
- vegetation pixel = ExG > 0
- vegetation present = vegetation cover >= 1% of pixels
Adjust `VEG_COVER_THRESHOLD` if needed.
"""

from __future__ import annotations

from pathlib import Path
import math

import numpy as np
import pandas as pd
from PIL import Image


# -----------------------------------------------------------------------------
# User settings
# -----------------------------------------------------------------------------
VEG_COVER_THRESHOLD = 0.0
PRESENCE_COVER_THRESHOLD = 1.0  # percent cover needed to mark vegetation present
IMAGE_EXTENSIONS = {".png", ".tif", ".tiff", ".jpg", ".jpeg", ".bmp"}


# -----------------------------------------------------------------------------
# Paths
# -----------------------------------------------------------------------------
SCRIPT_DIR = Path(__file__).resolve().parent
INPUT_DIR = SCRIPT_DIR / "warped_images"
OUTPUT_DIR = SCRIPT_DIR / "quadrat_data"
OUTPUT_FILE = OUTPUT_DIR / "warped_image_indices.csv"


# -----------------------------------------------------------------------------
# Helpers
# -----------------------------------------------------------------------------
def _to_float_array(arr: np.ndarray) -> np.ndarray:
    """Convert image array to float32 on a 0-255 scale."""
    if np.issubdtype(arr.dtype, np.integer):
        dtype_max = np.iinfo(arr.dtype).max
        if dtype_max <= 0:
            return arr.astype(np.float32)
        return arr.astype(np.float32) / dtype_max * 255.0

    arr = arr.astype(np.float32)
    finite_max = np.nanmax(arr)
    if finite_max <= 1.5:
        return arr * 255.0
    return arr


def _safe_divide(numerator: np.ndarray, denominator: np.ndarray) -> np.ndarray:
    out = np.full_like(numerator, np.nan, dtype=np.float32)
    mask = denominator != 0
    out[mask] = numerator[mask] / denominator[mask]
    return out


def _read_image(path: Path) -> np.ndarray:
    img = Image.open(path)
    arr = np.array(img)

    if arr.ndim == 2:
        arr = np.repeat(arr[:, :, None], 3, axis=2)
    elif arr.ndim == 3 and arr.shape[2] == 1:
        arr = np.repeat(arr, 3, axis=2)

    return _to_float_array(arr)


def _mean_or_nan(arr: np.ndarray) -> float:
    value = np.nanmean(arr)
    return float(value) if np.isfinite(value) else math.nan


def _compute_indices(image: np.ndarray) -> dict[str, float]:
    """Compute image-level vegetation metrics."""
    band_count = image.shape[2]
    r = image[:, :, 0]
    g = image[:, :, 1]
    b = image[:, :, 2]

    # RGB-based indices
    vari = _safe_divide(g - r, g + r - b)
    exg = 2.0 * g - r - b
    exr = 1.4 * r - g
    cive = 0.441 * r - 0.811 * g + 0.385 * b + 18.78745

    vegetation_mask = exg > VEG_COVER_THRESHOLD
    vegetation_cover_pct = float(np.mean(vegetation_mask) * 100.0)
    vegetation_present = int(vegetation_cover_pct >= PRESENCE_COVER_THRESHOLD)

    # NDVI / GNDVI only if an NIR band is present.
    ndvi = math.nan
    gndvi = math.nan
    if band_count >= 4:
        nir = image[:, :, 3]
        ndvi = _mean_or_nan(_safe_divide(nir - r, nir + r))
        gndvi = _mean_or_nan(_safe_divide(nir - g, nir + g))

    return {
        "vegetation_present": vegetation_present,
        "vegetation_cover_pct": vegetation_cover_pct,
        "ndvi_mean": ndvi,
        "gndvi_mean": gndvi,
        "vari_mean": _mean_or_nan(vari),
        "exg_mean": _mean_or_nan(exg),
        "exr_mean": _mean_or_nan(exr),
        "cive_mean": _mean_or_nan(cive),
        "band_count": int(band_count),
    }


# -----------------------------------------------------------------------------
# Main
# -----------------------------------------------------------------------------
def main() -> None:
    if not INPUT_DIR.exists():
        raise FileNotFoundError(f"Input folder not found: {INPUT_DIR}")

    OUTPUT_DIR.mkdir(parents=True, exist_ok=True)

    image_files = sorted(
        p for p in INPUT_DIR.iterdir() if p.is_file() and p.suffix.lower() in IMAGE_EXTENSIONS
    )

    if not image_files:
        raise FileNotFoundError(f"No image files found in {INPUT_DIR}")

    records: list[dict[str, object]] = []
    for path in image_files:
        try:
            image = _read_image(path)
            metrics = _compute_indices(image)
            records.append(
                {
                    "image_file": path.name,
                    **metrics,
                }
            )
        except Exception as exc:  # noqa: BLE001
            records.append(
                {
                    "image_file": path.name,
                    "vegetation_present": math.nan,
                    "vegetation_cover_pct": math.nan,
                    "ndvi_mean": math.nan,
                    "gndvi_mean": math.nan,
                    "vari_mean": math.nan,
                    "exg_mean": math.nan,
                    "exr_mean": math.nan,
                    "cive_mean": math.nan,
                    "band_count": math.nan,
                    "error_message": str(exc),
                }
            )

    df = pd.DataFrame.from_records(records)
    df.to_csv(OUTPUT_FILE, index=False)
    print(f"Wrote {len(df)} rows to {OUTPUT_FILE}")


if __name__ == "__main__":
    main()
