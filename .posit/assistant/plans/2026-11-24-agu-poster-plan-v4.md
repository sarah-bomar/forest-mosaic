# AGU 2026 poster plan v4 (42 x 42 in), Nov 24

Supersedes all earlier plans. Wording is observational throughout (no causal verbs).

## Design premises (settled)
- Unit of replication: burned/unburned unit pair, n = 6 pairs across 5 preserves (SHCP1 = B1 vs U1, SHCP2 = B2 vs U2). Contrast = Burned minus Unburned. All burns dormant-season, one burn per unit, no pre-fire data.
- Primary data: 240 transect plots (12 units). The 65 grid points (DANS, WARR) are used only as a descriptive cross-check.
- Midstory: radius taped along the slope, so plot surface area is fixed (28.27 m2). Use raw counts (`mid_total`, `mid_pyro`, `mid_mesic`, `mid_conifer`) and `count / (pi * 9) * 10000` for per-ha surface density. No slope correction. Ignore `mid_ha_*` in the master file.
- Slope correction applies only to overstory prism basal area (`over_ba_*`), a secondary subset (3-13 plots per unit).
- One plot has missing midstory data (field-team error): set to `NA`, exclude from that metric only, and log it.
- Ground cover `NA`s (`FINZ_U1-2-6`, `SHCP_B1-2-2`): exclude per metric. FTHI warped quadrat photos are authoritative (footnote on the poster).
- Do not use `ch1_master_processed.csv`. Keep the `Mn_kg_ha` spelling.

## Poster strategy
**One message:** Dormant-season burns 1-7 yr old are associated with consistently lower duff depth (6/6 pairs). Every other response is site-dependent or not detected, and without pre-fire baselines or quantitative goals, effectiveness cannot be judged, so here is a minimal monitoring template.

Audience flow (top to bottom, left to right): claim -> evidence -> what we can't say -> what to do instead.

**Word budget: 500-750 words at >= 32 pt (target ~650).** Figure text >= 26 pt.

| Block | Words |
|---|---|
| Title + 3 takeaways | 90 |
| Background and question | 70 |
| Site/design caption (cards are mostly figure) | 80 |
| Results captions (3 figures, ~50 each) | 150 |
| Goal-to-metric template (table) | 90 |
| Monitoring-kit caption + checklist | 90 |
| Limitations | 90 |
| Acknowledgments/refs (excluded from count) | - |

## Phase 0: Setup and QA (half day)
- [x] 0.1 `01_Scripts/ch1_05_AGU_analysis.R` (analysis) and `ch1_06_AGU_figures.R` (figures), one random-integer `set.seed()` at top of each. Outputs: `03_Figures/AGU_poster/`, `02_Data/processed/poster/`.
- [x] 0.2 Load master + metadata. Derive `site`, `design`, `trt`, `unit`, `pair` (grp), `years_since_burn` (2026 minus burn year), `burn_area_ha`, and `mid_*_surf` densities. Assert 305 plots (240/65), 12 transect units, and the unit counts below.
- [x] 0.3 `ch1_poster_qa.csv`: `NA` counts per metric x design, plots per unit, overstory n per unit, zero-fraction per response, and the `NA` plots above.
- [x] 0.4 Quick checks (one table, one line each in Limitations): BAF 30 plot (`WARR_U1-3-1`) with and without; FTHI `not_identifiable <= 0.20`; within-pair covariate imbalance (`slope`, `elev`, `northness`, `Base_Sat_Pct`).
- [x] 0.5 Parse `forest_sampling_methods_comparison.csv`. Recode `NA` Field Labor to "None". Order the factor levels None < Very Low < ... < Very High. Add a 3 m ground-taped midstory tally row (Low / Very Low / Very Low).

Planned counts: burned 120 (DANS 24, FINZ 12, FTHI 12, SHCP 48, WARR 24), unburned 120 (DANS 24, FINZ 24, FTHI 12, SHCP 36, WARR 24). Treat the FINZ imbalance as a limitation.

## Phase 1: Primary analysis, unit level (the numbers on the poster)
- [x] 1.1 Plot-to-unit means for ~12 metrics: duff depth, fuel height, woody fuel total, CWD, leaf litter, bare soil, herb total, invasive, woody pyrophytic cover, midstory total / pyrophytic / mesic density, `DIFN`. Overstory pyrophytic BA is secondary.
- [x] 1.2 `unit_contrasts.csv`: Burned minus Unburned per pair, with the within-unit plot range and a direction symbol.
- [x] 1.3 Across pairs: mean contrast, bootstrap or t-based 95% CI (df = 5), sign count (k of 6), and exact sign-test p reported descriptively. Label as exploratory (about 12 responses, no multiplicity adjustment). Phrase any CI spanning zero as "not detected".
- [x] 1.4 Grid vs transect cross-check (DANS, WARR) for duff, midstory density, litter, herb, `DIFN`. This one covers the WARR `DIFN` discrepancy (grid +8.4 vs transect +1.0) in a single sentence.
- [ ] 1.5 Time and size: dot plot of contrasts against `years_since_burn` with point size = burned area; no trend lines, no regression. Say "confounded with site" in the caption. Spearman only in the QA table.

## Phase 2: Secondary plot-level model (robustness only)
- [x] 2.1 `glmmTMB`: `y ~ trt + (1 | pair) + (1 | pair:trt)` for the responses the unit-level analysis flags or the poster highlights. Families: Gaussian (duff, `DIFN`), Gamma/Tweedie (fuels, CWD), `ordbeta` (cover proportions; report only if it converges and fits), `nbinom2` on raw midstory counts with no offset. Skip invasive and other zero-heavy responses if the fit fails.
- [x] 2.2 Report agreement (sign and rough magnitude) with Phase 1, not as a second source of headline numbers. If they disagree, Phase 1 wins and the disagreement goes in the QA file.
- [ ] 2.3 DHARMa residual checks and singular-fit log. Moran's I on residuals within units (`lat_NAD83`, `lon_NAD83`), reported in one Limitations line.
- [ ] 2.4 One-at-a-time covariate sensitivity (`elev`, `northness`, `Base_Sat_Pct`) for duff and midstory only. Drop `OM_pct` (censored at 12+ for 96 plots) and note soil values are composites shared across plots.
- [ ] 2.5 Cut from earlier plans: transect-subsampling bootstrap, Nakagawa variance-partition figure, SNR-per-method axis, multi-term time/area models.

## Phase 3: Figures (5 main, SVG/PDF at final size)
- [ ] F1. **Design and site map** (left): preserve map ordered by elevation, with paired units and a small schematic of the paired design, plus a site table (burn year, dormant season, burned ha, goals, pair covariates).
- [ ] F2. **Hero: pair-contrast panel.** For each of the ~8 headline responses, the 6 pair contrasts as dots (sites ordered by years since burn, colour-blind-safe palette), with the cross-pair mean and 95% CI. Duff depth first. Footer lists unmeasurable stated goals (tick reduction, wildfire prevention, habitat quality, cone opening).
- [ ] F3. **Understory/ground cover shifts:** diverging bars of litter, bare soil, herbs, pyrophytic and mesic woody cover, and invasive cover (FTHI footnote). Pair it with the midstory pyrophytic vs mesic density panel (DANS *Kalmia latifolia* caveat in the caption).
- [ ] F4. **Light cross-check:** `DIFN` by pair (sign flips) with the WARR grid-vs-transect comparison and 2 hemispherical photos. This is the "site dependence" message.
- [ ] F5. **Monitoring kit** (right): method x three ordered effort tiles (Field Labor, Office Labor, Instrument Cost). Empirical methods marked "detected / not detected" from Phase 1. Benchmarks: `Ocular Estimate`, `Photoload Technique`, `Drone Multispectral & RGB`, `Airborne / Drone LiDAR`, `Fixed-Area DBH & Botanical Plot`. Instead of a signal-to-noise axis, use the contrast CI width relative to the mean contrast, in words only.
- [ ] 3.6 Contact sheet PDF and a consistent site order and palette.

## Phase 4: Layout (42 x 42 in, 3 columns, 1:6 wireframe first)
- Top banner (5 in): claim-driven title and 3 takeaways (~90 words).
- Left (10.5 in): background, F1, design caption, a terminology box ("pyrophytic").
- Center (17 in): F2 hero at the top and F3 and F4 below, with only 3 figures so each stays large.
- Right (10.5 in): goal-to-metric operational template (goal, metric, pre-fire baseline, threshold, timing), F5, pre-fire screening checklist, limitations.
- Limitations (<= 90 words): 6 pairs, 1 burn per unit, no pre-fire baseline, dormant season only, time/site/area confounded, unbalanced plots (FINZ), thin overstory subsample, imperfect pair matching (FINZ base saturation 11% vs 30%), spatial autocorrelation checked but not removed, df = 5.
- Foundational citations to verify yourself (do not copy from this file): Brown 1974, Anderson 1978, Woodall and Monleon 2009, Chianucci et al. 2019, Nakagawa et al. 2017 (only if cited).

## Phase 5: Review and delivery
- [ ] 5.1 Clean-session run of both scripts (same seed, same outputs).
- [ ] 5.2 Number audit: every poster number against `unit_contrasts.csv`, the cross-pair summary table and `model_results.csv`.
- [ ] 5.3 Wording pass: word count 500-750, no causal verbs ("drive", "cause", "control", "determine"), CI-spans-zero claims phrased as "not detected".
- [ ] 5.4 Abstract reconciliation: understory light, pyrophytic recovery, invasive cover, plot counts (305 total: 165/140; transects 120/120) with an errata list for the talk.
- [ ] 5.5 Physical 1:6 proof, then press-ready 42 x 42 PDF, then archive scripts and CSVs.

## Priority if time runs short
1. Phase 0, Phase 1, F2 (hero), F3, limitations.
2. F1, F5, template table.
3. F4, Phase 2 robustness.
