# Carson Graphs

library(dplyr)
library(stringr)
library(ggplot2)
library(patchwork) # For combining plots side-by-side
library(Hmisc) # For 95% CI error bars (mean_cl_normal)

# ==========================================
# 1. Data Preparation & Cleaning
# ==========================================

# 1. Load and Clean Data
df <- read.csv("01_Scripts/chapters/ch1-field/prelim_ch1_data.csv")

df <- df %>%
  mutate(
    # Clean text and calculate midstory total
    Treatment = ifelse(Treatment == 'Unurned', 'Unburned', Treatment),
    Site = str_squish(Site),
    midstory_total = rowSums(
      select(., mid_pyro, mid_mesic, mid_conifer),
      na.rm = TRUE
    )
  )

# ==========================================
# 2. Time Since Burn Labeling & Ordering
# ==========================================
# Create a named vector for our specific labels
site_labels <- c(
  'DANS MTN' = 'DANS MTN\n(1 Yr Post-Burn)',
  'FINZEL' = 'FINZEL\n(2 Yrs Post-Burn)',
  'FORT HILL' = 'FORT HILL\n(2 Yrs Post-Burn)',
  'WARRIOR MTN' = 'WARRIOR MTN\n(2 Yrs Post-Burn)',
  'SIDLING HILL' = 'SIDLING HILL\n(4 & 7 Yrs Post-Burn)'
)

# Apply the labels and lock in the chronological order using factors
df$Site_Label <- factor(site_labels[df$Site], levels = unname(site_labels))

# Ensure Unburned is plotted first (left) and Burned second (right)
df$Treatment <- factor(df$Treatment, levels = c("Unburned", "Burned"))

# ==========================================
# 3. Significance Star Function
# ==========================================
# Function to calculate independent t-tests per site and generate star annotations
generate_stars <- function(data, var) {
  data %>%
    filter(!is.na(.data[[var]])) %>%
    group_by(Site_Label) %>%
    summarise(
      # Find the max value to know where to place the star on the y-axis
      max_val = max(.data[[var]], na.rm = TRUE),
      # Run t-test safely
      p_val = tryCatch(
        {
          t.test(
            .data[[var]] ~ Treatment,
            data = cur_data(),
            var.equal = FALSE
          )$p.value
        },
        error = function(e) NA
      )
    ) %>%
    mutate(
      star = case_when(
        is.na(p_val) ~ "",
        p_val < 0.001 ~ "***",
        p_val < 0.01 ~ "**",
        p_val < 0.05 ~ "*",
        p_val < 0.10 ~ ".",
        TRUE ~ "" # Blank if not significant
      ),
      y_pos = max_val * 1.15 # Place star 15% above the max bar height
    ) %>%
    filter(star != "")
}

# Base plotting function to keep code clean
create_plot <- function(data, y_var, title, y_label, x_label = "") {
  # Get significance stars for this specific variable
  stars_df <- generate_stars(data, y_var)

  ggplot(
    data %>% filter(!is.na(.data[[y_var]])),
    aes(x = Site_Label, y = .data[[y_var]], fill = Treatment)
  ) +
    stat_summary(
      fun = mean,
      geom = "bar",
      position = "dodge",
      color = "black",
      alpha = 0.9
    ) +
    stat_summary(
      fun.data = mean_cl_normal,
      geom = "errorbar",
      position = position_dodge(0.9),
      width = 0.2
    ) +
    # Add significance stars
    geom_text(
      data = stars_df,
      aes(x = Site_Label, y = y_pos, label = star),
      inherit.aes = FALSE,
      size = 6,
      fontface = "bold",
      vjust = 0
    ) +
    scale_fill_manual(
      values = c("Unburned" = "#D95F02", "Burned" = "#1B9E77")
    ) +
    theme_minimal(base_size = 14) +
    labs(title = title, y = y_label, x = x_label) +
    theme(
      plot.title = element_text(hjust = 0.5, face = "bold"),
      axis.text.x = element_text(angle = 0, hjust = 0.5), # Keep text flat for readability
      legend.position = "right"
    )
}

# ==========================================
# GRAPH 1: Abiotic Reset (Physical Changes)
# ==========================================
p_duff <- create_plot(
  df,
  "avg_duff_depth_cm",
  "Litter & Duff Reduction",
  "Depth (cm)"
)
p_mid <- create_plot(
  df,
  "midstory_total",
  "Midstory Stem Clearing",
  "Stem Count"
)

# Use patchwork to combine panels side-by-side
fig1 <- p_duff +
  p_mid +
  plot_annotation(
    title = 'The Abiotic Reset: Fire Successfully Alters the Physical Environment',
    theme = theme(
      plot.title = element_text(size = 20, hjust = 0.5, face = "bold")
    )
  ) +
  plot_layout(guides = "collect") # Share one legend

ggsave("Slide1_Abiotic_Reset.png", fig1, width = 16, height = 7, dpi = 300)

# ==========================================
# GRAPH 2: Biotic & Temporal Outcomes
# ==========================================
p_native <- create_plot(
  df,
  "total_pyro_herb",
  "Native Pyrophytic Recovery",
  "Average Cover (%)",
  "Sites Ordered Chronologically by Time Since Burn"
)
p_inv <- create_plot(
  df,
  "total_invasive",
  "Invasive Species Dominance",
  "Average Cover (%)",
  "Sites Ordered Chronologically by Time Since Burn"
)

# Use patchwork to combine panels side-by-side
fig2 <- p_native +
  p_inv +
  plot_annotation(
    title = 'Biotic Outcomes: Highly Dependent on Site History and Time Since Burn',
    theme = theme(
      plot.title = element_text(size = 20, hjust = 0.5, face = "bold")
    )
  ) +
  plot_layout(guides = "collect") # Share one legend

ggsave("Slide2_Biotic_Temporal.png", fig2, width = 16, height = 7, dpi = 300)

print("Plots successfully generated and saved to your working directory.")
