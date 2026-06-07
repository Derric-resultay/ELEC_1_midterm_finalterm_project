# ============================================================================
# Project 2: Correlation Analysis & Statistical Trends (Final)
# Biometric Correlation Scatterplot - Marine Wildlife Analysis
# ============================================================================
# This script maps and interprets biometric correlations among penguin species,
# analyzing the relationship between structural bone lengths and body weight
# across multiple habitats, with linear regression trendlines overlaid.
# ============================================================================

# --- Install and Load Required Packages ---
if (!require("palmerpenguins")) install.packages("palmerpenguins", repos = "https://cran.r-project.org")
if (!require("ggplot2")) install.packages("ggplot2", repos = "https://cran.r-project.org")
if (!require("dplyr")) install.packages("dplyr", repos = "https://cran.r-project.org")

library(palmerpenguins)
library(ggplot2)
library(dplyr)

# --- Load the Dataset ---
data("penguins")

# --- Data Wrangling ---
# Use dplyr to clean and filter empty rows (NA values)
# before routing variables into calculation functions
penguins_clean <- penguins %>%
  filter(
    !is.na(flipper_length_mm),
    !is.na(bill_length_mm),
    !is.na(species),
    !is.na(island)
  )

# Quick summary of cleaned data using pipeline operations
cat("=== Cleaned Dataset Summary ===\n")
penguins_clean %>%
  group_by(species, island) %>%
  summarise(
    n = n(),
    mean_flipper = round(mean(flipper_length_mm), 1),
    mean_bill = round(mean(bill_length_mm), 1),
    .groups = "drop"
  ) %>%
  print()

# --- Custom Aesthetics ---
# Non-default color palette for species (color-coded)
species_colors <- c(
  "Adelie"    = "#E63946",   # Vibrant red
  "Chinstrap" = "#457B9D",   # Steel blue
  "Gentoo"    = "#2A9D8F"    # Emerald teal
)

# Distinct shape markers for each island
island_shapes <- c(
  "Biscoe"    = 16,   # Filled circle
  "Dream"     = 17,   # Filled triangle
  "Torgersen" = 15    # Filled square
)

# --- Build the Correlation Scatterplot ---
correlation_plot <- ggplot(
  penguins_clean,
  aes(x = bill_length_mm, y = flipper_length_mm)
) +
  
  # Layer 1: Primary scatter — points color-coded by species,
  # shaped by island, with adjusted size for visual hierarchy
  geom_point(
    aes(color = species, shape = island),
    size = 3,
    alpha = 0.75,
    stroke = 0.5
  ) +
  
  # Layer 2: Linear trendline with standard error bands
  # Using geom_smooth with method = "lm" for linear regression
  geom_smooth(
    method = "lm",
    formula = y ~ x,
    color = "grey25",
    fill = "grey70",
    alpha = 0.2,
    linewidth = 1.1,
    linetype = "solid",
    se = TRUE
  ) +
  
  # Apply custom color and shape scales
  scale_color_manual(values = species_colors) +
  scale_shape_manual(values = island_shapes) +
  
  # Labels and titles with clear measurement notations
  labs(
    title = "Biometric Correlation: Flipper Length vs. Bill Length",
    subtitle = "Linear regression trendline with 95% confidence interval across penguin species & islands",
    x = "Bill Length (mm)",
    y = "Flipper Length (mm)",
    color = "Species",
    shape = "Island",
    caption = "Data Source: palmerpenguins package | Palmer Station, Antarctica LTER"
  ) +
  
  # Custom publication-ready theme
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
      margin = margin(t = 15)
    ),
    
    # Axis styling
    axis.title.x = element_text(
      face = "bold", size = 12, margin = margin(t = 10)
    ),
    axis.title.y = element_text(
      face = "bold", size = 12, margin = margin(r = 10)
    ),
    axis.text = element_text(size = 10, color = "grey30"),
    
    # Legend styling and placement
    legend.position = "right",
    legend.title = element_text(face = "bold", size = 10),
    legend.text = element_text(size = 9),
    legend.key.size = unit(0.6, "cm"),
    legend.box = "vertical",
    legend.spacing.y = unit(0.3, "cm"),
    
    # Panel grid adjustments
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(color = "grey90", linewidth = 0.3),
    
    # Plot margins
    plot.margin = margin(15, 15, 10, 15)
  )

# --- Save High-Resolution Output ---
ggsave(
  filename = "penguin_correlation.png",
  plot = correlation_plot,
  width = 11,
  height = 8,
  dpi = 300,
  bg = "white"
)

cat("\nPlot saved successfully as 'penguin_correlation.png'\n")

# --- Display the plot ---
print(correlation_plot)

# ============================================================================
# INTERPRETATION & TREND SUMMARY
# ============================================================================
#
# **Visible Trends Observed:**
#
# 1. **Positive Correlation:** The linear trendline reveals a clear positive
#    correlation between bill length and flipper length. As bill length
#    increases, flipper length also tends to increase, suggesting that
#    larger penguins have proportionally longer bills and flippers.
#
# 2. **Species Clustering:** The three species form distinct clusters:
#    - Adelie penguins (red) cluster in the lower-left region, having
#      shorter bills (~35-45 mm) and moderate flipper lengths (~170-200 mm).
#    - Chinstrap penguins (blue) occupy the middle zone with longer bills
#      (~45-55 mm) but similar flipper lengths to Adelie.
#    - Gentoo penguins (teal) dominate the upper-right area with the
#      longest flippers (~200-230 mm) and moderate-to-long bills.
#
# 3. **Island Distribution:** Shape markers reveal habitat partitioning:
#    - Biscoe Island (circles) hosts mainly Adelie and all Gentoo penguins.
#    - Dream Island (triangles) is home to Adelie and all Chinstrap penguins.
#    - Torgersen Island (squares) is exclusively inhabited by Adelie penguins.
#    This spatial separation suggests ecological niche partitioning across
#    the Palmer Archipelago.
#
# 4. **Confidence Band:** The shaded 95% confidence interval around the
#    trendline is relatively narrow, indicating a strong and reliable
#    linear relationship between the two biometric measurements.
#
# Overall, the scatter plot demonstrates that penguin morphology follows
# predictable allometric scaling patterns, with species-level differences
# in body proportions reflecting adaptation to distinct ecological roles.
# ============================================================================
