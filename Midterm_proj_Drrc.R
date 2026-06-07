# ============================================================================
# Project 1: Categorical Distributions & Morphized Anatomy (Midterm)
# Analytical Visualization Dashboard - Antarctic Penguin Species
# ============================================================================
# This script creates a publication-ready multi-panel figure (faceted plot)
# that highlights how distinct penguin species occupy different ecological
# niches based on their physical traits, using violin + boxplot layered geometry.
# ============================================================================

# --- Install and Load Required Packages ---
if (!require("palmerpenguins")) install.packages("palmerpenguins", repos = "https://cran.r-project.org")
if (!require("ggplot2")) install.packages("ggplot2", repos = "https://cran.r-project.org")
if (!require("dplyr")) install.packages("dplyr", repos = "https://cran.r-project.org")
if (!require("tidyr")) install.packages("tidyr", repos = "https://cran.r-project.org")

library(palmerpenguins)
library(ggplot2)
library(dplyr)
library(tidyr)

# --- Load the Dataset ---
data("penguins")

# --- Data Wrangling ---
# Remove rows with NA values in the key morphological columns
# Using dplyr pipelines (%>%) for clean data manipulation
penguins_clean <- penguins %>%
  drop_na(bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_g, species)

# Reshape data to long format for faceted multi-panel plotting
# Each physical trait becomes a row, enabling facet_wrap by measurement type
penguins_long <- penguins_clean %>%
  select(species, bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_g) %>%
  pivot_longer(
    cols = c(bill_length_mm, bill_depth_mm, flipper_length_mm, body_mass_g),
    names_to = "measurement",
    values_to = "value"
  ) %>%
  mutate(
    measurement = case_when(
      measurement == "bill_length_mm"    ~ "Bill Length (mm)",
      measurement == "bill_depth_mm"     ~ "Bill Depth (mm)",
      measurement == "flipper_length_mm" ~ "Flipper Length (mm)",
      measurement == "body_mass_g"       ~ "Body Mass (g)"
    ),
    # Set factor levels to control panel ordering
    measurement = factor(measurement, levels = c(
      "Bill Length (mm)", "Bill Depth (mm)",
      "Flipper Length (mm)", "Body Mass (g)"
    ))
  )

# --- Custom Color Palette ---
# Non-default, carefully chosen palette for the three species
species_colors <- c(
  "Adelie"    = "#FF6B35",   # Warm coral-orange
  "Chinstrap" = "#6A4C93",   # Deep purple
  "Gentoo"    = "#1B9AAA"    # Teal blue
)

# --- Build the Multi-Panel Anatomy Figure ---
anatomy_plot <- ggplot(penguins_long, aes(x = species, y = value, fill = species)) +
  
  # Layer 1: Violin chart to outline density shape
  geom_violin(
    alpha = 0.6,
    color = "grey30",
    linewidth = 0.4,
    trim = FALSE,
    scale = "width"
  ) +
  
  # Layer 2: Inner transparent boxplot to mark exact quartiles
  geom_boxplot(
    width = 0.2,
    alpha = 0.4,
    color = "grey20",
    outlier.shape = 21,
    outlier.size = 1.5,
    outlier.fill = "white",
    outlier.color = "grey40"
  ) +
  
  # Facet by measurement type — separating panels for each trait
  facet_wrap(~ measurement, scales = "free_y", ncol = 2) +
  
  # Apply custom color palette
  scale_fill_manual(values = species_colors) +
  
  # Labels and titles
  labs(
    title = "Morphological Distribution of Antarctic Penguin Species",
    subtitle = "Violin plots overlaid with boxplots showing density shape and quartile boundaries",
    x = "Species",
    y = "Measurement Value",
    fill = "Species",
    caption = "Data Source: palmerpenguins package | Palmer Station, Antarctica LTER"
  ) +
  
  # Custom theme for publication-ready appearance
  theme_minimal(base_size = 12) +
  theme(
    # Title styling
    plot.title = element_text(
      face = "bold", size = 16, hjust = 0.5, color = "grey10",
      margin = margin(b = 5)
    ),
    plot.subtitle = element_text(
      size = 10, hjust = 0.5, color = "grey40",
      margin = margin(b = 15)
    ),
    plot.caption = element_text(
      size = 8, color = "grey50", hjust = 1,
      margin = margin(t = 10)
    ),
    
    # Facet strip styling
    strip.text = element_text(
      face = "bold", size = 11, color = "grey15"
    ),
    strip.background = element_rect(
      fill = "grey92", color = NA
    ),
    
    # Axis styling
    axis.title.x = element_text(
      face = "bold", size = 11, margin = margin(t = 10)
    ),
    axis.title.y = element_text(
      face = "bold", size = 11, margin = margin(r = 10)
    ),
    axis.text = element_text(size = 9, color = "grey30"),
    
    # Legend placement and styling
    legend.position = "bottom",
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9),
    legend.key.size = unit(0.5, "cm"),
    
    # Panel grid
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1.2, "lines"),
    
    # Plot margins
    plot.margin = margin(15, 15, 10, 15)
  )

# --- Save High-Resolution Output ---
ggsave(
  filename = "penguin_distribution.png",
  plot = anatomy_plot,
  width = 12,
  height = 9,
  dpi = 300,
  bg = "white"
)

cat("Plot saved successfully as 'penguin_distribution.png'\n")

# --- Display the plot ---
print(anatomy_plot)

# ============================================================================
# INTERPRETATION & TREND SUMMARY
# ============================================================================
#
# **Visible Trends Observed:**
#
# 1. **Bill Length:** Chinstrap penguins exhibit the longest bills on average,
#    followed by Gentoo, while Adelie penguins have notably shorter bills.
#    The Adelie distribution is tightly clustered, suggesting less variation.
#
# 2. **Bill Depth:** Adelie and Chinstrap species show deeper bills compared
#    to Gentoo penguins, which have distinctly shallower bills. This supports
#    the idea that Gentoo occupies a different feeding niche.
#
# 3. **Flipper Length:** Gentoo penguins have significantly longer flippers
#    than both Adelie and Chinstrap, indicating stronger swimming adaptations.
#    The Gentoo distribution is well-separated from the other two species.
#
# 4. **Body Mass:** Gentoo penguins are the heaviest species, with a clear
#    separation from Adelie and Chinstrap. Chinstrap and Adelie show
#    overlapping mass distributions but Chinstrap tends slightly lighter.
#
# Overall, the faceted violin-boxplot visualization reveals that Gentoo
# penguins are morphologically distinct (larger body, longer flippers,
# shallower bills), while Adelie and Chinstrap share more similar body
# plans but differ in bill dimensions.
# ============================================================================
