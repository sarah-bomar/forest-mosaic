# Column Descriptions of `ch1_vars_master.csv`

**This master dataset is created by joining the canopy, DEM, fuel, ground cover, midstory/overstory, and soil output tables by `Plot_ID` (excluding `DANS_C*` DNR control plots).**  
*Source Script:* `01_Scripts/ch1_02_master_data_merge.R`

---

## IDENTIFIERS AND LOCATION

* `Plot_ID` = Unique identifier for each sampling plot.
  * **Site Codes:** Dans Mountain Wildlife Management Area (`DANS`), Finzel Swamp Preserve (`FINZ`), Ft. Hill Preserve (`FTHI`), Sideling Hill Creek Preserve (`SHCP`), Warrior Mountain (`WARR`)
  * **Grid Point Format:** `SiteCode_Treatment+G_PlotNumber` (e.g., `DANS_BG_01`)
  * **Transect Point Format:** `SiteCode_Treatment+Unit-Transect-Quadrat` (e.g., `DANS_B1-1-1`)
* `lat_NAD83` = Latitude in decimal degrees, referenced to the NAD83 datum (EPSG:4269).
* `lon_NAD83` = Longitude in decimal degrees, referenced to the NAD83 datum (EPSG:4269).

---

## TOPOGRAPHY

*All topographic metrics are derived from the USGS 3DEP 1/3 arc-second Digital Elevation Model (DEM):*  
U.S. Geological Survey, 2024, 1/3rd arc-second Digital Elevation Models (DEMs) - USGS National Map 3DEP Downloadable Data Collection: U.S. Geological Survey.  
* *Tile:* `USGS_13_n40w079_20260512.tif` (extracted in NAD83, EPSG:4269; elevation in meters)  
* *Download Link:* https://prd-tnm.s3.amazonaws.com/StagedProducts/Elevation/13/TIFF/historical/n40w079/USGS_13_n40w079_20260512.tif  
* *Source Script:* `01_Scripts/ch1_01_dem_output_vars.R`

* `elev` = Elevation in meters above sea level.
* `slope` = Terrain slope in degrees.
* `aspect` = Terrain aspect in degrees azimuth, measured clockwise from true north ($0^\circ\text{–}360^\circ$).
* `northness` = Cosine-transformed aspect (`cos(aspect * pi / 180)`). Values range from `-1` (due south) to `1` (due north).
* `eastness` = Sine-transformed aspect (`sin(aspect * pi / 180)`). Values range from `-1` (due west) to `1` (due east).
* `beers_aspect` = Beers transformed aspect index, calculated as `cos(45 - aspect) + 1`. Larger values indicate more northeast-facing terrain and smaller values indicate more southwest-facing terrain.
* `tpi` = Topographic Position Index (dimensionless). Positive values indicate locally higher terrain (ridges/knolls) relative to surrounding DEM pixels; negative values indicate locally lower terrain.
* `twi` = Topographic Wetness Index (dimensionless), calculated using WhiteboxTools D-Infinity flow accumulation and slope on a depression-breached DEM. Larger values indicate greater potential for moisture accumulation.
* `tpi_class` = Categorical topographic position class derived from `tpi`:
  * `ridge` = `tpi > 0.5`
  * `valley` = `tpi < -0.5`
  * `slope` = `-0.5 <= tpi <= 0.5`
* `aspect_class` = Categorical aspect class derived from `slope` and `aspect`:
  * `Flat (No Aspect)` = `slope < 2` degrees
  * `Warm (S/W)` = `slope >= 2` degrees and `135 <= aspect < 315`
  * `Cool (N/E)` = `slope >= 2` degrees and all other aspects (`aspect < 135` or `aspect >= 315`)

---

## GROUND COVER CLASSIFICATION

Ground cover was classified from top-down warped quadrat photographs using point-intercept image classification. Ecological cover values represent proportions (`0` to `1`) normalized over **identifiable points only** (excluding `"Not Identifiable"` points). Quadrats with `> 0.20` (`20%`) `"Not Identifiable"` cover (or missing quadrat photos) are set to `NA` across all ecological cover classes.  
*Source Scripts:* `01_Scripts/ch1_01_ground1_warp_quadrat_images.py`, `01_Scripts/ch1_01_ground2_classifier.R`, and `01_Scripts/ch1_01_ground4_output_vars.R`

* `bare_soil` = Proportion of identifiable cover classified as bare mineral soil.
* `leaf_litter` = Proportion of identifiable cover classified as leaf litter.
* `native_forbs` = Proportion of identifiable cover classified as native/non-target forb vegetation.
* `native_grasses` = Proportion of identifiable cover classified as native/non-target graminoid vegetation.
* `ferns` = Proportion of identifiable cover classified as ferns.
* `herb_total` = Total herbaceous cover proportion, calculated as the sum of `native_forbs`, `native_grasses`, and `ferns` prior to rounding.
* `woody_mesic` = Proportion of identifiable cover classified as mesic/fire-sensitive shrub and tree regeneration.
* `woody_pyrophytic` = Proportion of identifiable cover classified as fire-adapted (pyrophytic) shrub and tree regeneration.
* `woody_conifer` = Proportion of identifiable cover classified as woody coniferous regeneration (combining raw `"Woody Conifer"` and `"Woody Coniferous"` labels).
* `invasive` = Proportion of identifiable cover classified as target invasive species (*Berberis thunbergii*, *Microstegium vimineum*, or *Persicaria perfoliata*).
* `live_tree` = Proportion of identifiable cover classified as coarse live tree base/surface root material.
* `moss_lichen` = Proportion of identifiable cover classified as bryophytes (moss) or lichen.
* `rock` = Proportion of identifiable cover classified as exposed surface rock.
* `not_identifiable` = Proportion of **all** classified points in the quadrat assigned to `"Not Identifiable"` (shadows, blur, or obstruction). Retained even when `> 0.20` for quality-control filtering.
* `gc_hill_q0` = Ground-cover functional group richness ($q = 0$, count of living vegetation functional groups present out of 8: `native_forbs`, `native_grasses`, `ferns`, `woody_mesic`, `woody_pyrophytic`, `woody_conifer`, `invasive`, and `moss_lichen`).
* `gc_hill_q1` = Ground-cover functional Shannon diversity ($q = 1$, $\exp(H')$ calculated across the 8 living vegetation functional groups re-normalized to sum to 1; `NA` when total living vegetation cover is `0` or quadrat is `NA`).
* `gc_hill_q2` = Ground-cover functional Simpson diversity ($q = 2$, $1 / \sum p_i^2$ calculated across the 8 living vegetation functional groups re-normalized to sum to 1; `NA` when total living vegetation cover is `0` or quadrat is `NA`).

---

## MIDSTORY AND OVERSTORY STRUCTURE, COMPOSITION, AND DIVERSITY

Direct field measurements. Midstory stems (`< 3"` DBH, height `>= 1.37 m`) were tallied within a **3 m horizontal-radius circular plot** ($28.27\text{ m}^2$). Overstory trees (`>= 3"` DBH) were sampled at grid points and 3 of 12 transect quadrats per unit using variable-radius prism sweeps (`10` or `30` imperial BAF) with slope-angle correction ($\sec\theta$). Unsampled overstory plots remain `NA`.  
*Source Script:* `01_Scripts/ch1_01_midstory-overstory_output_vars.R`

### Sampling & Geometry
* `baf_imperial` = Imperial basal area factor (`10` or `30` $\text{ft}^2\text{ acre}^{-1}$) used for the variable-radius prism sweep at the plot.
* `slope_corr` = Slope correction factor ($\sec\theta = \sqrt{1 + (\text{Slope}/100)^2}$) applied to convert horizontal plot area and variable-radius prism counts to slope-corrected stand metrics.

### Midstory Stem Counts & Metric Density (`3 m` radius = `28.27 m^2`)
* `mid_pyro` = Raw count of pyrophytic hardwood/shrub stems in the midstory plot.
* `mid_mesic` = Raw count of mesic (fire-sensitive) broadleaf stems in the midstory plot.
* `mid_conifer` = Raw count of conifer stems in the midstory plot.
* `mid_total` = Total raw midstory stem count (`mid_pyro + mid_mesic + mid_conifer`).
* `mid_ha_pyro` = Slope-corrected pyrophytic midstory stem density ($\text{stems ha}^{-1}$).
* `mid_ha_mesic` = Slope-corrected mesic midstory stem density ($\text{stems ha}^{-1}$).
* `mid_ha_conifer` = Slope-corrected conifer midstory stem density ($\text{stems ha}^{-1}$).
* `mid_ha_total` = Slope-corrected total midstory stem density ($\text{stems ha}^{-1}$).

### Overstory Slope-Corrected Basal Area ($\text{m}^2\text{ ha}^{-1}$)
* `over_ba_pyro` = Slope-corrected basal area of pyrophytic overstory trees ($\text{m}^2\text{ ha}^{-1}$).
* `over_ba_mesic` = Slope-corrected basal area of mesic overstory trees ($\text{m}^2\text{ ha}^{-1}$).
* `over_ba_conifer` = Slope-corrected basal area of conifer overstory trees ($\text{m}^2\text{ ha}^{-1}$).
* `over_ba_invasive` = Slope-corrected basal area of invasive overstory trees ($\text{m}^2\text{ ha}^{-1}$).
* `over_ba_total` = Total slope-corrected overstory basal area ($\text{m}^2\text{ ha}^{-1}$).

### Relative Composition, Pyrophytic Dominance & Recruitment Gap
* `over_pyro_pct` = Percentage of total overstory basal area composed of pyrophytic species (`0–100%`; `NA` when `over_ba_total == 0`).
* `over_mesic_pct` = Percentage of total overstory basal area composed of mesic species (`0–100%`).
* `over_conifer_pct` = Percentage of total overstory basal area composed of conifer species (`0–100%`).
* `over_invasive_pct` = Percentage of total overstory basal area composed of invasive species (`0–100%`).
* `mid_pyro_pct` = Percentage of total midstory stems composed of pyrophytic species (`0–100%`; `NA` when `mid_total == 0`).
* `mid_mesic_pct` = Percentage of total midstory stems composed of mesic species (`0–100%`).
* `mid_conifer_pct` = Percentage of total midstory stems composed of conifer species (`0–100%`).
* `over_pyro_index` = Overstory pyrophytic dominance index, calculated as `(over_ba_pyro - over_ba_mesic) / over_ba_total` (ranges from `-1` [100% mesic] to `+1` [100% pyrophytic]).
* `mid_pyro_index` = Midstory pyrophytic dominance index, calculated as `(mid_pyro - mid_mesic) / mid_total` (ranges from `-1` [100% mesic] to `+1` [100% pyrophytic]).
* `recruit_gap_pyro` = Pyrophytic recruitment gap (`over_pyro_pct - mid_pyro_pct`, in percentage points). Positive values indicate pyrophytic dominance in the canopy that is absent from the midstory cohort.

### Taxonomic Diversity (Hill Numbers, $q = 0, 1, 2$)
* `over_hill_q0` = Overstory species/taxon richness ($q = 0$, count of distinct taxa detected in the prism sweep).
* `over_hill_q1` = Overstory Shannon diversity ($q = 1$, exponential of Shannon entropy $\exp(H')$, effective number of common taxa).
* `over_hill_q2` = Overstory Simpson diversity ($q = 2$, inverse Simpson index $1 / \sum p_i^2$, effective number of dominant taxa).
* `mid_hill_q0` = Midstory species/taxon richness ($q = 0$, count of distinct taxa tallied in the 3 m plot).
* `mid_hill_q1` = Midstory Shannon diversity ($q = 1$, $\exp(H')$; `NA` when `mid_total == 0`).
* `mid_hill_q2` = Midstory Simpson diversity ($q = 2$, $1 / \sum p_i^2$; `NA` when `mid_total == 0`).

---

## FUEL LOADS AND FOREST FLOOR

Calculated using the Brown (1974) planar-intersect method with eastern oak–hickory specific gravities (Anderson 1978) and quadratic mean diameters (Woodall & Monleon 2009). Woody fuel loadings are expressed in megagrams per hectare ($\text{Mg ha}^{-1}$).  
*Source Script:* `01_Scripts/ch1_01_fuel_output_vars.R`

* `Mg_ha_1hr` = Loading of 1-hour fine woody debris ($0'' < \text{diameter} < 0.25''$; 3 m transect).
* `Mg_ha_10hr` = Loading of 10-hour fine woody debris ($0.25'' \le \text{diameter} < 1''$; 3 m transect).
* `Mg_ha_100hr` = Loading of 100-hour fine woody debris ($1'' \le \text{diameter} < 3''$; 3 m transect).
* `Mg_ha_FWD_total` = Total fine woody debris loading (`Mg_ha_1hr + Mg_ha_10hr + Mg_ha_100hr`).
* `Mg_ha_CWD_sound` = Loading of sound coarse woody debris ($\text{diameter} \ge 3''$; 10 m transect).
* `Mg_ha_CWD_rotten` = Loading of rotten coarse woody debris ($\text{diameter} \ge 3''$; 10 m transect).
* `Mg_ha_CWD_total` = Total coarse woody debris loading (`Mg_ha_CWD_sound + Mg_ha_CWD_rotten`).
* `Mg_ha_woody_total` = Total downed woody fuel loading (`Mg_ha_FWD_total + Mg_ha_CWD_total`).
* `duff_depth_cm` = Mean organic duff depth in centimeters, averaged from two measurements per quadrat.
* `fuel_height_cm` = Mean litter/woody fuel-bed height in centimeters, averaged from three measurements per quadrat.

---

## CANOPY DENSITY AND LIGHT AVAILABILITY

Derived from hemispherical canopy photographs captured with a Vivitar 8 mm $f/3.5$ fisheye lens on a Nikon D60 (APS-C) camera and processed in `hemispheR` (`Intermodes` zonal thresholding, $\gamma = 1$, $70^\circ$ max zenith angle, stereographic projection). Definitions follow `hemispheR::canopy_fisheye()`.  
*Source Script:* `01_Scripts/ch1_01_canopy_output_vars.R`

* `Le` = Effective leaf area index ($\text{m}^2\text{ m}^{-2}$), accounting for foliage clumping.
* `L` = Actual (clumping-corrected) leaf area index ($\text{m}^2\text{ m}^{-2}$) estimated from the angular gap-fraction profile.
* `LX` = Lang–Xiang clumping index (`Le / L`, dimensionless).
* `LXG1` = Gap-distribution clumping index calculated using the 1st method of Chianucci et al. (2019).
* `LXG2` = Gap-distribution clumping index calculated using the 2nd method of Chianucci et al. (2019).
* `DIFN` = Diffuse non-interceptance (`%`), representing the percentage of diffuse sky radiation transmitted through the canopy. Larger values indicate greater understory light availability.
* `MTA.ell` = Mean leaf tilt angle (degrees) estimated using the ellipsoidal leaf-angle distribution model.
* `x` = Ellipsoidal leaf-angle distribution parameter (dimensionless).
* `thd` = Image binarization threshold value(s) applied across the four zonal quadrants (N–E–S–W), stored as an underscore-delimited string.

---

## SOIL PROPERTIES

Soil test results from composite mineral-soil samples analyzed by the University of Delaware Soil Testing Laboratory, with extractable nutrient loadings converted from $\text{lbs acre}^{-1}$ to $\text{kg ha}^{-1}$.  
*Source Script:* `01_Scripts/ch1_01_soil_output_vars.R`

* `Soil_ID` = Composite soil sample identifier mapped to each `Plot_ID`.
* `Date_Soil_Collected` = Date on which the soil sample was collected.
* `pH` = Soil water pH.
* `P_Index` = Mehlich-3 phosphorus fertility index (dimensionless).
* `K_Index` = Mehlich-3 potassium fertility index (dimensionless).
* `Mg_Index` = Mehlich-3 magnesium fertility index (dimensionless).
* `Ca_Index` = Mehlich-3 calcium fertility index (dimensionless).
* `B_kg_ha` = Extractable boron concentration ($\text{kg ha}^{-1}$).
* `Mn_kg_ha` = Extractable manganese concentration ($\text{kg ha}^{-1}$).
* `Zn_kg_ha` = Extractable zinc concentration ($\text{kg ha}^{-1}$).
* `SO4S_kg_ha` = Extractable sulfate-sulfur concentration ($\text{kg ha}^{-1}$).
* `OM_pct` = Soil organic matter content by loss-on-ignition (`%`; values exceeding laboratory upper reporting bounds may appear as `"12.0+"` or `"12+"`).
* `Buffer_pH` = Adams–Evans buffered soil pH used to estimate lime requirements.
* `P_sat_Pct` = Phosphorus saturation ratio (`%`).
* `CEC_meq_100g` = Estimated cation exchange capacity ($\text{meq } 100\text{ g}^{-1}$).
* `Base_Sat_Pct` = Base saturation (`%`).
* `Lime_Blueberries` = Laboratory limestone recommendation for blueberries ($\text{tons acre}^{-1}$).
* `Lime_ShadeTrees` = Laboratory limestone recommendation for shade trees ($\text{tons acre}^{-1}$).
* `Lime_GroundCovers` = Laboratory limestone recommendation for ground cover vegetation ($\text{tons acre}^{-1}$).