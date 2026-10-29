## Plan: Prescribed-Burn Case Studies

The recommended design is five site-specific case studies, followed by a cautious cross-site synthesis. Because you currently have only one post-treatment survey, burned-versus-unburned differences should be described as treatment-associated contrasts, not causal treatment effects.

**Steps**

1. **Reconstruct the analysis dataset**
   - Preserve `Site`, `Subsite`, `Treatment`, `Transect`, `Quadrat`, `Plot_ID`, field date, and sampling hierarchy.
   - Treat SHCP B1 and SHCP B2 as separate management histories.
   - Add verified management metadata:
     - DANS: 2 years post-burn, approximately 150 acres
     - WARR: 2 years post-burn, approximately 300 acres
     - FTHI: 2 years post-burn
     - SHCP B1: 3 years post-burn
     - FINZ: 4 years post-burn
     - SHCP B2: 7 years post-burn
   - Audit treatment labels against `B`/`U` identifiers.
   - Audit full joins and distinguish missing observations from true zeros.
   - Do not treat grid and transect IDs as equivalent without spatial linkage.

2. **Exploratory analysis**
   - Map burned and unburned plots by site, unit, terrain, and sampling design.
   - Evaluate treatment balance across elevation, slope, aspect, TPI, TWI, and stand structure.
   - Identify which environments are associated with:
     - Greater invasive cover
     - Greater native herbaceous cover
     - More pyrophytic regeneration
     - More mesic or conifer regeneration
     - Higher fine/coarse fuel loads
     - Greater duff depth and fuel-bed height
     - More open canopies
   - Use composition plots for ground cover rather than independent tests of every cover category.
   - Summarize missingness, zeros, and effective sample sizes by response domain.

3. **Analyze each site as a case study**
   - Begin each case study with management context, unit size, years since burning, terrain, treatment allocation, and sampling limitations.
   - Estimate burned-versus-unburned contrasts within comparable units or terrain strata.
   - Use unit/subsite as the primary replication level, with transects and quadrats treated as nested observations.
   - Prioritize a small set of focal outcomes:
     - Native herbaceous cover
     - Invasive cover
     - Pyrophytic and mesic regeneration
     - Midstory stem counts
     - Fine and coarse woody fuels
     - Duff depth
     - Canopy openness (`DIFN`)
   - Use appropriate models:
     - Binomial/fractional or beta models for cover
     - Negative-binomial models for stem counts
     - Lognormal or Gamma models for fuels and duff
     - Gaussian models for canopy metrics after diagnostics
   - Treat soil variables mainly as site context because many plots share the same `Soil_ID`.

4. **Cross-site synthesis**
   - Test whether treatment contrasts differ by site using site-by-treatment interactions.
   - Summarize site-specific effects using standardized effect sizes and uncertainty intervals.
   - Treat years since burn and unit size as explanations for heterogeneity, not independent causal predictors. They are confounded with site and management history.
   - Avoid reporting one pooled treatment effect if site responses differ substantially.

5. **Final inference and reporting**
   - Prespecify primary outcomes, model families, hierarchy, missing-data rules, zero handling, and multiplicity control.
   - Report findings using causal language only where design supports it. Otherwise use “associated with,” “consistent with,” and “observed contrast.”
   - Include sensitivity analyses for spatial grouping, missing data, zero-inflated responses, influential plots, and repeated soil values.
   - Frame the final result as: **what kinds of locations show different post-burn conditions, how those patterns vary among management contexts, and which observed patterns are consistent with prescribed-burning objectives.**

**Relevant files**

- [ch1_vars_master.csv](02_Data/processed/ch1_vars_master.csv) — current outcome table.
- [ch1_02_master_data_merge.R](01_Scripts/ch1_02_master_data_merge.R) — current full-join workflow.
- [ch1_vars_master_metadata.qmd](02_Data/metadata/ch1_vars_master_metadata.qmd) — variable definitions and units.
- [legacy_sep30_data_analysis.py](01_Scripts/legacy_sep30_data_analysis.py) — prior treatment reconstruction and exploratory analyses.
- [legacy_ch1_01_field_data_cleaning.qmd](01_Scripts/legacy_ch1_01_field_data_cleaning.qmd) — raw treatment and sampling structure.

**Verification**

1. Confirm treatment counts at site, unit, transect, and plot levels.
2. Produce a domain-specific join and completeness audit.
3. Verify that no pre-burn measurements are available for the current analysis.
4. Confirm the effective treatment replication level.
5. Fit one design-aware model for each response family and compare with naive plot-level models as diagnostics.
6. Reassess conclusions under sensitivity analyses.

**Key decision**

The analysis should not claim that prescribed burning caused the observed differences from this dataset alone. It can identify which site conditions and landscape positions are associated with different post-burn outcomes, quantify burned-versus-unburned contrasts, and establish hypotheses for future repeated monitoring.
