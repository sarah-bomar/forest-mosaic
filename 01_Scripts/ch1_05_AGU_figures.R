#' @title AGU Poster Figures
#' @date 11-25-26
#' Draft v0. Reads the results tables written by ch1_05_AGU_analysis.R and
#' draws F1-F5 at final poster size (42 x 42 in poster; columns 10.5 / 17 / 10.5 in).
#' All text in figures is 26 pt at final size. Figure widths (inches) match the inner width of
#' their poster column (12.1 left, 14.9 centre, 11.3 right), so the poster layout places them at
#' scale 1. If you change a column width in the .typ file, change the matching width here.
#' Palette follows the earlier poster: cream page, earth tones, transparent figure backgrounds.

# 0. SETUP ----
set.seed(901)
library(here)
library(tidyverse)
library(patchwork)
library(sf)
library(ragg)
library(svglite)

res_dir <- here("02_Data/processed/ch1_agu_poster")
fig_dir <- here("04_Deliverables/AGU_2026/agu_figures")
dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)

font_family <- "Helvetica Neue"
txt_pt <- 26
txt_mm <- txt_pt / .pt

theme_poster <- function() {
  theme_minimal(base_size = txt_pt, base_family = font_family) +
    theme(
      text = element_text(size = txt_pt),
      axis.text = element_text(size = txt_pt, colour = "black"),
      axis.title = element_text(size = txt_pt),
      strip.text = element_text(size = txt_pt, face = "bold", hjust = 0),
      legend.text = element_text(size = txt_pt),
      legend.title = element_text(size = txt_pt),
      plot.title = element_text(size = txt_pt, face = "bold"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#d9d3c1"),
      # Transparent backgrounds so figures sit on the poster's cream page
      plot.background = element_rect(fill = NA, colour = NA),
      panel.background = element_rect(fill = NA, colour = NA),
      legend.background = element_rect(fill = NA, colour = NA),
      legend.key = element_rect(fill = NA, colour = NA),
      plot.margin = ggplot2::margin(8, 16, 8, 8)
    )
}

# Saves a PNG (used by the draft poster) and an SVG (vector, for the final)
save_fig <- function(plot, name, width, height) {
  ggsave(file.path(fig_dir, paste0(name, ".png")), plot, width = width, height = height,
         dpi = 200, device = ragg::agg_png, bg = "transparent")
  ggsave(file.path(fig_dir, paste0(name, ".svg")), plot, width = width, height = height,
         device = svglite::svglite, bg = "transparent")
  invisible(plot)
}

# 1. LOAD RESULTS ----
unit_contrasts <- read_csv(file.path(res_dir, "unit_contrasts.csv"), show_col_types = FALSE)
pair_summary <- read_csv(file.path(res_dir, "pair_summary.csv"), show_col_types = FALSE)
xcheck <- read_csv(file.path(res_dir, "grid_transect_crosscheck.csv"), show_col_types = FALSE)
methods <- read_csv(file.path(res_dir, "methods_effort.csv"), show_col_types = FALSE)
methods_to_responses <- read_csv(file.path(res_dir, "methods_to_responses.csv"), show_col_types = FALSE)

meta <- read_csv(here("02_Data/metadata/ch1_site_metadata.csv"), show_col_types = FALSE) |>
  transmute(pair = Site, burn_year = Year, years_since_burn = 2026 - Year,
            burn_area_ha = parse_number(`Burn Unit Area`))

master <- read_csv(here("02_Data/processed/ch1_vars_master.csv"), show_col_types = FALSE) |>
  mutate(
    site = str_extract(Plot_ID, "^[A-Z]+"),
    design = if_else(str_detect(Plot_ID, "^[A-Z]+_[BU]G_"), "grid", "transect"),
    trt = str_match(Plot_ID, "^[A-Z]+_([BU])")[, 2],
    unit_num = str_match(Plot_ID, "^[A-Z]+_[BU](\\d+)-")[, 2],
    pair = if_else(site == "SHCP", paste0("SHCP", unit_num), site)
  )

# 2. SHARED ORDER, PALETTE, LABELS ----
# Pairs run from the most recent burn to the oldest (ties broken by burned area)
pair_order <- meta |> arrange(years_since_burn, burn_area_ha) |> pull(pair)
pair_lab <- meta |>
  mutate(lab = paste0(pair, " \u00B7 ", years_since_burn, " yr")) |>
  select(pair, lab) |>
  arrange(match(pair, pair_order))

# Earth-toned palette to match the earlier poster. Pairs use muted, colour-blind-distinguishable hues
# that differ in lightness; treatment uses burnt orange (burned) and slate (unburned)
pal_pair <- c(DANS = "#2F5D7C", FTHI = "#D9A441", FINZ = "#4E8C6A",
              WARR = "#B5678C", SHCP1 = "#C9602B", SHCP2 = "#86BBD0")
pal_trt <- c(B = "#B5622A", U = "#4F6475")
ink <- "#2a1f17"

metric_labels <- c(
  duff_depth_cm = "Duff depth (cm)",
  fuel_height_cm = "Fuel height (cm)",
  Mg_ha_woody_total = "Woody fuel (Mg/ha)",
  Mg_ha_CWD_total = "CWD (Mg/ha)",
  leaf_litter = "Litter cover (pp)",
  bare_soil = "Bare soil cover (pp)",
  herb_total = "Herb cover (pp)",
  invasive = "Invasive cover (pp)",
  woody_pyrophytic = "Pyrophytic woody (pp)",
  woody_mesic = "Mesic woody (pp)",
  mid_total_surf = "Midstory (stems/ha)",
  mid_pyro_surf = "Pyrophytic midstory (stems/ha)",
  mid_mesic_surf = "Mesic midstory (stems/ha)",
  DIFN = "Light, DIFN (%)"
)
# Cover contrasts are plotted in percentage points (pp)
pp_metrics <- c("leaf_litter", "bare_soil", "herb_total", "invasive", "woody_pyrophytic", "woody_mesic")
scale_factor <- \(metric) if_else(metric %in% pp_metrics, 100, 1)

# 3. F2: PAIR CONTRASTS (HERO) ----
# One panel per response; dots are the six pair contrasts, diamond is the across-pair mean with a 95% t interval
contrast_plot <- function(metrics, nrow = 1, wrap_width = 12) {
  info <- pair_summary |>
    filter(metric %in% metrics) |>
    mutate(
      scl = scale_factor(metric),
      mean_contrast = mean_contrast * scl,
      ci_low = ci_low * scl,
      ci_high = ci_high * scl,
      panel = paste0(str_wrap(unname(metric_labels[metric]), wrap_width), "\n",
                     k_neg, " of ", n_pairs, " lower")
    ) |>
    arrange(match(metric, metrics))

  dots <- unit_contrasts |>
    filter(metric %in% metrics) |>
    left_join(info |> select(metric, panel), by = "metric") |>
    left_join(pair_lab, by = "pair") |>
    mutate(
      contrast = contrast * scale_factor(metric),
      panel = factor(panel, levels = info$panel),
      y = factor(lab, levels = c("All pairs", rev(pair_lab$lab)))
    )

  sm <- info |>
    mutate(panel = factor(panel, levels = info$panel),
           y = factor("All pairs", levels = levels(dots$y)))

  ggplot(dots, aes(contrast, y)) +
    geom_vline(xintercept = 0, linetype = "dashed", linewidth = 1) +
    geom_point(size = 5, colour = "#7a6a5c") +
    geom_linerange(data = sm, aes(x = mean_contrast, xmin = ci_low, xmax = ci_high),
                   linewidth = 2.5, colour = ink) +
    geom_point(data = sm, aes(x = mean_contrast), shape = 18, size = 10, colour = ink) +
    facet_wrap(~ panel, nrow = nrow, scales = "free_x") +
    scale_x_continuous(breaks = scales::breaks_pretty(3), guide = guide_axis(check.overlap = TRUE)) +
    labs(x = "Burned minus unburned", y = NULL) +
    theme_poster() +
    theme(panel.grid.major.y = element_line(colour = "grey90"),
          panel.spacing.x = unit(0.5, "in"))
}

# Single-panel version: contrasts are standardized by the SD of the 12 unit-level means (6 B + 6 U)
# so responses share one axis. Nested bars are 85/90/95% t-intervals (df = n_pairs - 1).
f2_metrics <- c("duff_depth_cm", "leaf_litter", "mid_total_surf", "DIFN",
                "Mg_ha_woody_total", "herb_total")
f2_labels <- c(duff_depth_cm = "Duff depth (cm)", leaf_litter = "Litter cover (%)",
               mid_total_surf = "Midstory stems (stems/ha)", DIFN = "Diffuse light (DIFN)",
               Mg_ha_woody_total = "Woody fuel (Mg/ha)", herb_total = "Herbaceous cover (%)")
ci_levels <- c(0.85, 0.90, 0.95)

f2_sd <- unit_contrasts |>
  filter(metric %in% f2_metrics) |>
  pivot_longer(c(mean_B, mean_U), values_to = "v") |>
  summarise(sd_units = sd(v, na.rm = TRUE), .by = metric)

f2_dots <- unit_contrasts |>
  filter(metric %in% f2_metrics) |>
  left_join(f2_sd, by = "metric") |>
  mutate(z = contrast / sd_units)

f2_sum <- f2_dots |>
  summarise(m = mean(z), se = sd(z) / sqrt(n()), n = n(), .by = metric) |>
  mutate(
    lo90 = m - qt(0.950, n - 1) * se, hi90 = m + qt(0.950, n - 1) * se,
    lo95 = m - qt(0.975, n - 1) * se, hi95 = m + qt(0.975, n - 1) * se,
    lab = factor(f2_labels[metric], levels = rev(f2_labels[f2_metrics]))
  )
f2_dots <- f2_dots |>
  left_join(f2_sum |> select(metric, lab), by = "metric")

# Figure is 26.8 in wide x 7.3 in tall; text is 28 pt Helvetica
f2_w <- 26.8; f2_h <- 7.3; f2_pt <- 28
f2_cols <- c(ci95 = "#C8581A", ci90 = "#2B6CB0")

f2 <- ggplot(f2_sum, aes(y = lab)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 1, colour = ink) +
  geom_point(data = f2_dots, aes(x = z), size = 5, colour = "#7a6a5c", alpha = 0.45) +
  geom_linerange(aes(xmin = lo95, xmax = hi95), linewidth = 2, colour = f2_cols[["ci95"]]) +
  geom_linerange(aes(xmin = lo90, xmax = hi90), linewidth = 8, colour = f2_cols[["ci90"]]) +
  geom_point(aes(x = m), shape = 21, size = 10, stroke = 3, fill = "white", colour = ink) +
  labs(x = "Standardized paired contrast (Burned \u2212 Unburned)", y = NULL) +
  theme_poster() +
  theme(text = element_text(size = f2_pt, family = "Helvetica"),
        axis.text = element_text(size = f2_pt, family = "Helvetica", colour = "black"),
        axis.title = element_text(size = f2_pt, family = "Helvetica"),
        panel.grid.major.y = element_blank())
f2
save_fig(f2, "F2_pair_contrasts", width = f2_w, height = f2_h)

# 4. F3: UNDERSTORY AND MIDSTORY ----
short_labels <- c(leaf_litter = "Leaf litter", bare_soil = "Bare soil", herb_total = "Herbs",
                  woody_pyrophytic = "Pyrophytic woody", woody_mesic = "Mesic woody",
                  invasive = "Invasive", mid_pyro_surf = "Pyrophytic", mid_mesic_surf = "Mesic")

# Bar = across-pair mean; line = 95% t interval; dots = the six pair contrasts
bar_panel <- function(metrics, xlab, title) {
  lev <- rev(unname(short_labels[metrics]))
  sm <- pair_summary |>
    filter(metric %in% metrics) |>
    mutate(scl = scale_factor(metric),
           mean_contrast = mean_contrast * scl, ci_low = ci_low * scl, ci_high = ci_high * scl,
           y = factor(unname(short_labels[metric]), levels = lev))
  dots <- unit_contrasts |>
    filter(metric %in% metrics) |>
    mutate(contrast = contrast * scale_factor(metric),
           y = factor(unname(short_labels[metric]), levels = lev),
           pair = factor(pair, levels = pair_order))
  ggplot() +
    geom_col(data = sm, aes(mean_contrast, y), fill = "#e2dccb", width = 0.65) +
    geom_linerange(data = sm, aes(x = mean_contrast, xmin = ci_low, xmax = ci_high, y = y),
                   linewidth = 2.5) +
    geom_point(data = dots, aes(contrast, y, colour = pair), size = 5) +
    geom_vline(xintercept = 0, linewidth = 1) +
    scale_colour_manual(values = pal_pair, breaks = pair_order, name = NULL) +
    scale_x_continuous(breaks = scales::breaks_pretty(4)) +
    labs(x = xlab, y = NULL, title = title) +
    theme_poster() +
    theme(panel.grid.major.y = element_blank())
}

f3_cover <- c("leaf_litter", "bare_soil", "herb_total", "woody_pyrophytic", "woody_mesic", "invasive")
f3a <- bar_panel(f3_cover, "Burned minus unburned (pp)", "Ground cover")
f3b <- bar_panel(c("mid_pyro_surf", "mid_mesic_surf"), "Stems per ha", "Midstory density")
clear_bg <- plot_annotation(theme = theme(plot.background = element_rect(fill = NA, colour = NA)))

f3 <- (f3a | f3b) + plot_layout(widths = c(3, 2), guides = "collect") + clear_bg &
  theme(legend.position = "bottom") &
  guides(colour = guide_legend(nrow = 1))
save_fig(f3, "F3_understory", width = 14.9, height = 5.5)

# 5. F4: LIGHT (DIFN) AND GRID vs TRANSECT ----
# Pair-level DIFN contrasts are the DIFN panel of F2; F4 shows how the sampling design changes the answer
f4b_dat <- xcheck |>
  filter(metric == "DIFN") |>
  pivot_longer(c(contrast_transect, contrast_grid), names_to = "design", values_to = "contrast") |>
  mutate(design = recode(design, contrast_transect = "Transect", contrast_grid = "Grid"))

f4b <- ggplot(f4b_dat, aes(contrast, site)) +
  geom_vline(xintercept = 0, linetype = "dashed", linewidth = 1) +
  geom_line(aes(group = site), colour = "grey60", linewidth = 2) +
  geom_point(aes(colour = design), size = 8) +
  scale_colour_manual(values = c(Transect = "#5B3A29", Grid = "#3C8D93"), name = NULL) +
  labs(x = "DIFN contrast (%)", y = NULL, title = "Diffuse light (DIFN), burned minus unburned") +
  theme_poster() +
  theme(legend.position = "bottom")

f4c_labels <- c(duff_depth_cm = "Duff", mid_total_surf = "Midstory", leaf_litter = "Litter",
                herb_total = "Herbs", DIFN = "Light")
f4c <- xcheck |>
  mutate(metric = factor(unname(f4c_labels[metric]), levels = rev(unname(f4c_labels))),
         agreement = if_else(same_sign, "Same sign", "Sign differs")) |>
  ggplot(aes(site, metric, fill = agreement)) +
  geom_tile(colour = "white", linewidth = 3) +
  scale_fill_manual(values = c("Same sign" = "#5B8FA8", "Sign differs" = "#E3A857"), name = NULL) +
  guides(fill = guide_legend(nrow = 1)) +
  labs(x = NULL, y = NULL, title = "Grid vs transect") +
  theme_poster() +
  theme(legend.position = "bottom", panel.grid = element_blank())

f4 <- f4b + f4c + plot_layout(widths = c(1.3, 1)) + clear_bg
save_fig(f4, "F4_light", width = 14.9, height = 5.1)

# 5b. F7: GRID vs TRANSECT AT DANS AND WARR ----
# One contrast per site x design (single unit pair each), so no intervals are drawn.
# Contrasts use the same per-response SD as F2 so axes are comparable across the poster.
f7_lab <- c(duff_depth_cm = "Duff depth", mid_total_surf = "Midstory stems",
            leaf_litter = "Litter cover", herb_total = "Herbaceous cover", DIFN = "Diffuse light")

gt_dat <- xcheck |>
  pivot_longer(c(contrast_transect, contrast_grid), names_to = "design", values_to = "contrast") |>
  left_join(f2_sd, by = "metric") |>
  mutate(z = contrast / sd_units,
         design = recode(design, contrast_transect = "Transect", contrast_grid = "Grid"),
         lab = factor(f7_lab[metric], levels = rev(f7_lab)),
         site = recode(site, DANS = "Dans Mountain", WARR = "Warrior Mountain"))

f7_short <- c(duff_depth_cm = "Duff", mid_total_surf = "Midstory", leaf_litter = "Litter",
              herb_total = "Herbs", DIFN = "Light")
gt_wide <- gt_dat |>
  select(site, metric, design, z) |>
  pivot_wider(names_from = design, values_from = z) |>
  mutate(lab = f7_short[metric],
         agreement = if_else(sign(Transect) == sign(Grid), "Same sign", "Sign differs"))

# Points on the dashed 1:1 line agree across designs; points in the off-diagonal quadrants differ in sign
f7 <- ggplot(gt_wide, aes(Transect, Grid)) +
  geom_hline(yintercept = 0, colour = "grey60") + geom_vline(xintercept = 0, colour = "grey60") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", linewidth = 1, colour = ink) +
  geom_point(aes(colour = agreement), size = 8) +
  geom_text_repel(aes(label = lab), size = 28 / .pt, family = "Helvetica", seed = 2931,
                  box.padding = 0.5, point.padding = 0.6, min.segment.length = Inf) +
  facet_wrap(~ site) +
  coord_cartesian(xlim = c(-3.8, 2.2), ylim = c(-3.4, 2.2)) +
  scale_colour_manual(values = c("Same sign" = "#5B8FA8", "Sign differs" = "#E3A857"), name = NULL) +
  labs(x = "Transect contrast", y = "Grid contrast") +
  theme_poster() +
  theme(text = element_text(size = 28, family = "Helvetica"),
        axis.text = element_text(size = 28, family = "Helvetica", colour = "black"),
        axis.title = element_text(size = 28, family = "Helvetica"),
        strip.text = element_text(size = 28, family = "Helvetica", face = "bold"),
        legend.text = element_text(size = 28, family = "Helvetica"),
        legend.position = "bottom",
        legend.box.background = element_rect(fill = "#f1eedd", colour = "grey40"),
        legend.box.margin = ggplot2::margin(4, 10, 4, 10),
        panel.grid = element_blank(),
        panel.spacing.x = unit(0.4, "in"))
# 14.6 in wide; 6.2 in tall leaves about 2.8 in of the 9 in box for title and caption
save_fig(f7, "F7_grid_vs_transect", width = 14.6, height = 6.2)

# 6. F5: MONITORING KIT ----
effort_levels <- c("None", "Very Low", "Low", "Moderate", "High", "Very High")
effort_short <- c("None", "V. low", "Low", "Mod.", "High", "V. high")

method_rows <- tribble(
  ~sampling_method, ~label,
  "Point Profile Measurement", "Duff point profile",
  "Planar Intercept (Brown's Method)", "Planar intercept",
  "Photoload Technique", "Photoload",
  "Photo-Quadrat (Downward)", "Photo-quadrat",
  "Ocular Estimate (Fixed Quadrat)", "Ocular estimate",
  "Drone Multispectral & RGB (UAS)", "Drone multispectral",
  "Hemispherical Photo (Fisheye)", "Hemispherical photo",
  "Airborne / Drone LiDAR (ALS/UAS)", "Airborne LiDAR",
  "3 m Ground-Taped Midstory Tally", "Midstory 3 m tally",
  "Variable-Radius Plot (Prism)", "Prism plot",
  "Fixed-Area DBH & Botanical Plot", "Fixed-area DBH plot"
)
stopifnot(all(method_rows$sampling_method %in% methods$sampling_method))

# Methods used in this study carry a bullet
used_methods <- union(methods_to_responses$sampling_method, "Variable-Radius Plot (Prism)")
method_rows <- method_rows |>
  mutate(label = if_else(sampling_method %in% used_methods, paste0("\u2022 ", label), label))
row_levels <- rev(method_rows$label)

f5_effort <- methods |>
  inner_join(method_rows, by = "sampling_method") |>
  pivot_longer(c(field_labor, office_labor, instrument_cost), names_to = "dimension", values_to = "level") |>
  mutate(level = factor(level, levels = effort_levels),
         dimension = recode(dimension, field_labor = "Field", office_labor = "Office", instrument_cost = "Gear"),
         label = factor(label, levels = row_levels))

# Highest confidence level (80/90/95%) at which any response measured by the method excluded zero
f5_result <- methods_to_responses |>
  slice_max(max_ci_level, n = 1, by = sampling_method, with_ties = FALSE) |>
  transmute(sampling_method,
            result = case_when(max_ci_level >= 0.95 ~ "95%", max_ci_level >= 0.90 ~ "90%",
                               max_ci_level >= 0.80 ~ "80%", .default = "none")) |>
  right_join(method_rows, by = "sampling_method") |>
  mutate(result = replace_na(result, "n/a"), dimension = "Detected",
         label = factor(label, levels = row_levels))

f5 <- ggplot(f5_effort, aes(dimension, label)) +
  geom_tile(aes(fill = level), colour = "grey70", linewidth = 1, width = 0.95, height = 0.9) +
  geom_text(data = f5_result, aes(label = result), size = txt_mm, fontface = "bold") +
  scale_x_discrete(position = "top", limits = c("Field", "Office", "Gear", "Detected")) +
  scale_fill_manual(values = c("#f1e6c8", "#e3c88b", "#cf9f55", "#a8703a", "#7a4a27", "#3f2615"),
                    limits = effort_levels, drop = FALSE, labels = effort_short, name = NULL) +
  guides(fill = guide_legend(nrow = 2)) +
  labs(x = NULL, y = NULL) +
  theme_poster() +
  theme(legend.position = "bottom", panel.grid = element_blank(),
        legend.key.size = unit(0.35, "in"), legend.text = element_text(size = txt_pt))
save_fig(f5, "F5_monitoring_kit", width = 11.3, height = 8.8)

# 7. F1: SITE MAPS AND DESIGN SCHEMATIC ----
# Plot locations are projected (UTM 17N, metres) and centred on each pair, so each panel has its own scale bar
plot_sf <- master |>
  filter(!is.na(lat_NAD83), !is.na(lon_NAD83)) |>
  st_as_sf(coords = c("lon_NAD83", "lat_NAD83"), crs = 4269, remove = FALSE) |>
  st_transform(26917)
xy <- st_coordinates(plot_sf)
plot_xy <- plot_sf |>
  st_drop_geometry() |>
  mutate(x = xy[, 1], y = xy[, 2]) |>
  mutate(x = x - mean(x), y = y - mean(y), .by = pair)

# Preserves ordered by mean plot elevation, highest first
pair_elev <- master |>
  summarise(elev = mean(elev, na.rm = TRUE), .by = pair) |>
  arrange(desc(elev))

site_map <- function(p, legend = FALSE) {
  d <- plot_xy |> filter(pair == p)
  # Square window around the plots so every panel has the same shape
  side <- 1.6 * max(diff(range(d$x)), diff(range(d$y)), 20)
  xlim <- mean(range(d$x)) + c(-0.5, 0.5) * side
  ylim <- mean(range(d$y)) + c(-0.5, 0.5) * side
  nice <- c(10, 20, 50, 100, 200, 500, 1000, 2000, 5000)
  bar_len <- nice[max(1, findInterval(side / 3, nice))]
  x0 <- xlim[1] + 0.05 * side
  y0 <- ylim[1] + 0.05 * side
  elev <- pair_elev |> filter(pair == p) |> pull(elev)
  ggplot(d, aes(x, y, colour = trt, shape = design)) +
    geom_point(size = 4.5, alpha = 0.9) +
    annotate("segment", x = x0, xend = x0 + bar_len, y = y0, yend = y0, linewidth = 2, colour = "black") +
    annotate("text", x = x0, y = y0 + 0.03 * side, label = paste(bar_len, "m"), hjust = 0, vjust = 0,
             size = txt_mm, family = font_family) +
    scale_colour_manual(values = pal_trt, limits = c("B", "U"), labels = c("Burned", "Unburned"), name = NULL) +
    scale_shape_manual(values = c(transect = 16, grid = 17), limits = c("transect", "grid"),
                       labels = c("Transect plot", "Grid point"), name = NULL) +
    coord_fixed(xlim = xlim, ylim = ylim, expand = FALSE) +
    labs(title = paste0(p, "\n", round(elev), " m")) +
    theme_void(base_family = font_family) +
    theme(text = element_text(size = txt_pt),
          plot.title = element_text(size = txt_pt, face = "bold"),
          legend.text = element_text(size = txt_pt),
          legend.position = if (legend) "bottom" else "none",
          plot.margin = ggplot2::margin(4, 16, 20, 4))
}

# Only the DANS panel carries a legend (it has both plot types); patchwork places it once under the grid
f1_map <- wrap_plots(map(pair_elev$pair, \(p) site_map(p, legend = p == "DANS")), ncol = 3) +
  plot_layout(guides = "collect") +
  plot_annotation(theme = theme(legend.position = "bottom",
                                plot.background = element_rect(fill = NA, colour = NA)))
save_fig(f1_map, "F1_site_maps", width = 9.8, height = 7.8)

# Paired-design schematic: the pair is the unit of replication
mini <- tibble(pair = pair_order, x = 0.35 + (seq_along(pair_order) - 1) * 1.6)

f1_schematic <- ggplot() +
  annotate("rect", xmin = 0.3, xmax = 4.6, ymin = 5.6, ymax = 8.6,
           fill = pal_trt[["B"]], alpha = 0.18, colour = pal_trt[["B"]], linewidth = 1.5) +
  annotate("rect", xmin = 5.4, xmax = 9.7, ymin = 5.6, ymax = 8.6,
           fill = pal_trt[["U"]], alpha = 0.18, colour = pal_trt[["U"]], linewidth = 1.5) +
  annotate("text", x = 2.45, y = 7.6, label = "Burned unit", size = txt_mm, fontface = "bold", family = font_family) +
  annotate("text", x = 7.55, y = 7.6, label = "Unburned unit", size = txt_mm, fontface = "bold", family = font_family) +
  annotate("text", x = 2.45, y = 6.4, label = "12-24 plots", size = txt_mm, family = font_family) +
  annotate("text", x = 7.55, y = 6.4, label = "12-24 plots", size = txt_mm, family = font_family) +
  annotate("segment", x = 4.7, xend = 5.3, y = 7.1, yend = 7.1, linewidth = 1.5,
           arrow = arrow(ends = "both", length = unit(0.15, "in"))) +
  annotate("text", x = 5, y = 9.5, label = "contrast = burned \u2212 unburned", size = txt_mm,
           fontface = "bold", family = font_family) +
  geom_rect(data = mini, aes(xmin = x, xmax = x + 0.65, ymin = 2.6, ymax = 3.6), fill = pal_trt[["B"]], alpha = 0.5) +
  geom_rect(data = mini, aes(xmin = x + 0.7, xmax = x + 1.35, ymin = 2.6, ymax = 3.6), fill = pal_trt[["U"]], alpha = 0.5) +
  geom_text(data = mini, aes(x = x + 0.675, y = 1.9, label = pair), size = txt_mm * 0.95, family = font_family) +
  annotate("text", x = 5, y = 4.5, label = "6 pairs across 5 preserves", size = txt_mm, family = font_family) +
  annotate("text", x = 5, y = 0.7, label = "Unit of replication: the pair (n = 6)", size = txt_mm,
           fontface = "bold", family = font_family) +
  coord_cartesian(xlim = c(0, 10), ylim = c(0, 10), expand = FALSE) +
  theme_void()
save_fig(f1_schematic, "F1_design_schematic", width = 12.1, height = 4)

# 7b. PCA: ABIOTIC GRADIENTS WITH SHCP1 AND SHCP2 SEPARATED ----
# Transect plots only. Variables are the covariates used in the sensitivity models (elev, northness,
# Base_Sat_Pct) plus the next-ranked topographic predictors from the random forest (twi, slope).
# The PCA is descriptive: axes summarize covariation among abiotic variables, not responses.
library(ggrepel)
pca_vars <- c("elev", "northness", "twi", "slope", "Base_Sat_Pct")
pca_lab <- c(elev = "Elevation", northness = "Northness", twi = "Topographic\nWetness Index",
             slope = "Slope", Base_Sat_Pct = "Base Saturation\nPercentage")
pca_cols <- c(DANS = "#5E5A24", FINZ = "#6B7785", FTHI = "#E3CF7A",
              WARR = "#D98B4A", SHCP1 = "#2F7F86", SHCP2 = "#9B6B8E")

pca_dat <- master |>
  filter(design == "transect") |>
  select(Plot_ID, pair, trt, all_of(pca_vars)) |>
  drop_na() |>
  mutate(pair = factor(pair, levels = names(pca_cols)),
         trt = factor(trt, levels = c("B", "U"), labels = c("Burned", "Unburned")))
pca_fit <- prcomp(pca_dat[pca_vars], center = TRUE, scale. = TRUE)
pca_imp <- summary(pca_fit)$importance[2, 1:2] * 100
pca_scores <- bind_cols(pca_dat, as_tibble(pca_fit$x[, 1:2]))
pca_ld <- as.data.frame(pca_fit$rotation[, 1:2]) |>
  rownames_to_column("variable") |>
  mutate(PC1 = PC1 * 4, PC2 = PC2 * 4, lab = pca_lab[variable])

f_pca <- ggplot() +
  geom_hline(yintercept = 0, colour = "grey75") + geom_vline(xintercept = 0, colour = "grey75") +
  geom_point(data = pca_scores, aes(PC1, PC2, colour = pair, shape = trt), size = 3.5, alpha = 0.8) +
  geom_segment(data = pca_ld, aes(x = 0, y = 0, xend = PC1, yend = PC2),
               arrow = arrow(length = unit(0.25, "cm")), colour = "#3b1f0b", linewidth = 1) +
  geom_text_repel(data = pca_ld, aes(PC1, PC2, label = lab), colour = "#3b1f0b", fontface = "bold",
                  size = 28 / .pt, family = "Helvetica", lineheight = 0.9, box.padding = 0.6,
                  seed = 4817, segment.colour = NA) +
  scale_colour_manual(values = pca_cols, name = "Site") +
  scale_shape_manual(values = c(Burned = 16, Unburned = 17), name = "Treatment") +
  guides(colour = guide_legend(order = 1, nrow = 1, override.aes = list(size = 5, alpha = 1)),
         shape = guide_legend(order = 2, nrow = 1, override.aes = list(size = 5, alpha = 1))) +
  labs(x = sprintf("PC1 (%.1f%%)", pca_imp[1]), y = sprintf("PC2 (%.1f%%)", pca_imp[2])) +
  theme_poster() +
  theme(text = element_text(size = 28, family = "Helvetica"),
        axis.text = element_text(size = 28, family = "Helvetica", colour = "black"),
        axis.title = element_text(size = 28, family = "Helvetica"),
        legend.text = element_text(size = 28, family = "Helvetica", margin = ggplot2::margin(l = 2, r = 6)),
        legend.title = element_text(size = 28, family = "Helvetica", face = "bold"),
        legend.position = "bottom", legend.box = "horizontal",
        legend.background = element_blank(),
        legend.box.background = element_rect(fill = "#f1eedd", colour = "grey40"),
        legend.box.margin = ggplot2::margin(4, 10, 4, 10),
        legend.margin = ggplot2::margin(2, 4, 2, 4),
        legend.key.spacing.x = unit(3, "pt"), legend.key.width = unit(14, "pt"),
        legend.spacing.x = unit(10, "pt"),
        panel.grid.major = element_blank(), panel.grid.minor = element_blank())
save_fig(f_pca, "F6_pca_sites", width = 18, height = 8.5)

# 8. SITE TABLE AND CONTACT SHEET ----
# Read by the poster layout (04_Deliverables/AGU_2026/ch1_agu_poster_draft.typ)
plots_n <- master |>
  filter(design == "transect") |>
  count(pair, trt) |>
  pivot_wider(names_from = trt, values_from = n, names_prefix = "n_")

site_table <- meta |>
  left_join(plots_n, by = "pair") |>
  arrange(match(pair, pair_order)) |>
  transmute(Pair = pair, `Burn year` = burn_year, `Burned (ha)` = burn_area_ha,
            `Plots B/U` = paste0(n_B, "/", n_U))
write_csv(site_table, file.path(fig_dir, "site_table.csv"))

# Contact sheet: all figures on one page for a quick consistency check (3.6 in the plan)
contact_files <- file.path(fig_dir, paste0(c("F1_site_maps", "F1_design_schematic", "F2_pair_contrasts",
                                             "F3_understory", "F4_light", "F5_monitoring_kit"), ".png"))
contact_grobs <- map(contact_files, \(f) wrap_elements(grid::rasterGrob(png::readPNG(f), interpolate = TRUE)))
contact_sheet <- wrap_plots(contact_grobs, ncol = 3)
ggsave(file.path(fig_dir, "contact_sheet.pdf"), contact_sheet, width = 22, height = 12)
Objective: