# This script reads in raw field photos.
# The user clicks the 4 inside corners of the quadrat
# The script flattens the quadrat into a perfect top-down square, saving it to the warped_images folder

# BEFORE SWITCHING CONSOLE TO PYTHON
## reticulate::use_virtualenv("r-reticulate", required = TRUE)

# SET WORKING DIRECTORY TO THE CORRECT FOLDER

import glob
import os
from pathlib import Path

import cv2
import numpy as np
from PIL import Image, ImageDraw, ImageFont

# --- 1. Setup Paths & Parameters ---
root_dir = Path("ch1_01_warp_quadrat_images.py").resolve().parent
input_folder = root_dir / "02_Data/raw/ch1_quadrat_images/"
output_folder = root_dir / "02_Data/processed/ch1_warped_quadrat_images/"
target_dimension = 1000  # Outputs a perfect 1000x1000 pixel square
padding_top = 60         # Creates a dedicated 60px tall header banner above the image

# Look for TIFF files (handles both .tif and .tiff)
all_image_files = glob.glob(os.path.join(input_folder, "*2026*.[tT][iI][fF]*"))

# Filter out files that have already been processed
processed_files = set(f.stem for f in output_folder.glob("*2026*.[tT][iI][fF]*"))
image_files = [f for f in all_image_files if Path(f).stem not in processed_files]

print(f"Found {len(all_image_files)} total TIFF files with '2026' in the name")
print(f"Already processed: {len(processed_files)}")
print(f"Remaining to process: {len(image_files)}")
print()
for f in image_files:
    print(f"  - {f}")
print()

# Global variables to track state across the mouse handler
clicks = []
img_base = None

# --- UI Render Engine ---
def update_display():
    global clicks, img_base, padding_top
    
    # 1. Add a dedicated charcoal border ONLY to the top of the image
    display = cv2.copyMakeBorder(img_base, padding_top, 0, 0, 0, cv2.BORDER_CONSTANT, value=[40, 40, 40])
    
    # 2. Draw the visual feedback dots
    for i, pt in enumerate(clicks):
        win_x = pt[0]
        win_y = pt[1] + padding_top
        if i < 4:
            cv2.circle(display, (win_x, win_y), 5, (0, 0, 255), -1)  # Red for quadrat corners
        else:
            cv2.circle(display, (win_x, win_y), 6, (255, 0, 0), -1)  # Blue for gray card
            
    # 3. Determine the current instruction message based on exact click order
    if len(clicks) == 0:
        msg = "Step 1: Click the TOP-LEFT corner of the PVC quadrat."
    elif len(clicks) == 1:
        msg = "Step 2: Click the TOP-RIGHT corner of the PVC quadrat."
    elif len(clicks) == 2:
        msg = "Step 3: Click the BOTTOM-RIGHT corner of the PVC quadrat."
    elif len(clicks) == 3:
        msg = "Step 4: Click the BOTTOM-LEFT corner of the PVC quadrat."
    elif len(clicks) == 4:
        msg = "Step 5: Corners set! Click the CENTER of the 18% Gray Card."
    else:
        msg = "Ready! Press ANY KEY on your keyboard to process and save."
        
    # 4. Convert OpenCV image (BGR) to PIL (RGB) to use clean system fonts
    display_rgb = cv2.cvtColor(display, cv2.COLOR_BGR2RGB)
    pil_img = Image.fromarray(display_rgb)
    draw = ImageDraw.Draw(pil_img)
    
    try:
        # 'Arial.ttf' is capitalized on macOS system paths
        font = ImageFont.truetype("Arial.ttf", 16)
    except IOError:
        font = ImageFont.load_default()
        
    draw.text((20, 20), msg, font=font, fill=(255, 255, 255))
    
    # 5. Convert back to OpenCV format and display the window
    final_display = cv2.cvtColor(np.array(pil_img), cv2.COLOR_RGB2BGR)
    cv2.imshow("Quadrat Pre-Processing", final_display)


# --- Mouse Click Event Handler ---
def click_event(event, x, y, flags, params):
    global clicks, padding_top
    if event == cv2.EVENT_LBUTTONDOWN:
        if y < padding_top:
            return
        if len(clicks) >= 5:
            return
            
        img_x = x
        img_y = y - padding_top
        clicks.append([img_x, img_y])
        
        update_display()


# --- 2. Processing Loop ---
for img_path in image_files:
    filename = os.path.basename(img_path)
    base_name = os.path.splitext(filename)[0]
    output_path = os.path.join(output_folder, base_name + "_warped.png")
    
    if os.path.exists(output_path):
        continue

    img = cv2.imread(img_path)
    if img is None:
        print(f"Error reading {filename}. Skipping.")
        continue
        
    scale_percent = 30 
    width = int(img.shape[1] * scale_percent / 100)
    height = int(img.shape[0] * scale_percent / 100)
    img_base = cv2.resize(img, (width, height))
    
    clicks = []
    
    # --- MAC-SPECIFIC WINDOW FIX ---
    cv2.startWindowThread() 
    
    cv2.namedWindow("Quadrat Pre-Processing")
    cv2.setMouseCallback("Quadrat Pre-Processing", click_event)
    update_display()
    
    cv2.waitKey(0)  # Execution pauses here until a key press
    
    # --- MAC-SPECIFIC CLOSE FIX ---
    cv2.destroyAllWindows()
    cv2.waitKey(1) # Forces macOS to flush the window event queue
    

    # --- 3. Execute Color Correction and Warp ---
    if len(clicks) == 5:
        quadrat_corners = np.float32(clicks[:4]) * (100 / scale_percent)
        gray_card_pt = np.int32(np.array(clicks[4]) * (100 / scale_percent))
        
        print(f"Processing {filename}...")
        
        # --- WHITE BALANCE CORRECTION ---
        x, y = gray_card_pt[0], gray_card_pt[1]
        box = 20 
        roi = img[max(0, y-box):min(img.shape[0], y+box), max(0, x-box):min(img.shape[1], x+box)]
        
        mean_b, mean_g, mean_r = cv2.mean(roi)[:3]
        avg_gray = (mean_b + mean_g + mean_r) / 3.0
        
        scale_b = avg_gray / mean_b if mean_b > 0 else 1.0
        scale_g = avg_gray / mean_g if mean_g > 0 else 1.0
        scale_r = avg_gray / mean_r if mean_r > 0 else 1.0
        
        b, g, r = cv2.split(img)
        b = np.clip(b * scale_b, 0, 255).astype(np.uint8)
        g = np.clip(g * scale_g, 0, 255).astype(np.uint8)
        r = np.clip(r * scale_r, 0, 255).astype(np.uint8)
        corrected_img = cv2.merge([b, g, r])
        
        # --- GEOMETRIC WARP ---
        destination_corners = np.float32([
            [0, 0], 
            [target_dimension, 0], 
            [target_dimension, target_dimension], 
            [0, target_dimension]
        ])
        
        matrix = cv2.getPerspectiveTransform(quadrat_corners, destination_corners)
        warped_img = cv2.warpPerspective(corrected_img, matrix, (target_dimension, target_dimension))
        
        cv2.imwrite(output_path, warped_img)
        print(f"Success: Color-corrected and flattened {output_path}")
    else:
        print(f"Skipped {filename} - You must click exactly 5 times (4 corners + 1 gray card).")


