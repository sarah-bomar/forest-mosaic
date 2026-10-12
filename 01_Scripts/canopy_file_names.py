import csv
import os
import re
from pathlib import Path


def natural_sort_key(filename):
    """Sorts filenames naturally (e.g., '2' before '10', '004' before '010')."""
    return [
        int(c) if c.isdigit() else c.lower()
        for c in re.split(r"(\d+)", str(filename))
    ]


def extract_first_number(filename):
    """Extracts the first set of digits from a filename as an integer (e.g., '004' -> 4)."""
    match = re.search(r"\d+", filename)
    return int(match.group()) if match else None


def main():
    folder = Path("SHCP 100126 canopy")
    csv_file = folder / "canopy_file_naming.csv"

    if not csv_file.exists():
        print(
            "❌ Error: 'canopy_file_naming.csv' was not found in this folder."
        )
        return

    # 1. Parse CSV: Column A (index 0) -> Column G (index 6)
    csv_mapping = {}
    csv_rows = []
    with open(csv_file, mode="r", encoding="utf-8-sig") as f:
        reader = csv.reader(f)
        for row in reader:
            if len(row) >= 7:
                col_a = row[0].strip()
                col_g = row[6].strip()
                if col_a.isdigit() and col_g:
                    num = int(col_a)
                    csv_mapping[num] = col_g
                    csv_rows.append((num, col_g))

    # 2. Get photo files in current folder
    ignore_extensions = {".csv", ".py", ".ds_store"}
    photo_files = [
        f
        for f in folder.iterdir()
        if f.is_file()
        and f.suffix.lower() not in ignore_extensions
        and not f.name.startswith(".")
    ]

    # Sort files naturally
    photo_files.sort(key=lambda f: natural_sort_key(f.name))

    print(
        f"Found {len(photo_files)} photo files and {len(csv_mapping)} rows in CSV.\n"
    )

    # 3. Determine new target name for each file
    rename_pairs = []
    for idx, file_path in enumerate(photo_files):
        file_num = extract_first_number(file_path.name)
        target_filename = None

        # Strategy A: Match by extracted number (e.g., '004.NEF' -> 4 -> CSV Col A = 4)
        if file_num is not None and file_num in csv_mapping:
            target_filename = csv_mapping[file_num]

        # Strategy B: Match by sequence order if renumbered starting from 1
        elif idx < len(csv_rows):
            target_filename = csv_rows[idx][1]

        if target_filename:
            # Ensure file extension is preserved if Column G lacks one
            if not Path(target_filename).suffix:
                target_filename += file_path.suffix

            rename_pairs.append((file_path, folder / target_filename))

    if not rename_pairs:
        print("❌ No matching files found to rename.")
        return

    # 4. Perform safe two-pass rename (using temp names to prevent collisions)
    print("Renaming files...")
    temp_pairs = []
    for idx, (src, dst) in enumerate(rename_pairs):
        temp_file = folder / f"__temp_{idx:04d}__{src.suffix}"
        src.rename(temp_file)
        temp_pairs.append((temp_file, dst))

    for temp_file, dst in temp_pairs:
        temp_file.rename(dst)
        print(f"  ✓ Renamed to: {dst.name}")

    print(f"\n🎉 Successfully renamed {len(rename_pairs)} files!")


if __name__ == "__main__":
    main()