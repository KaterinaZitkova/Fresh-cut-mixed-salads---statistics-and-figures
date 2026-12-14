# =============================================================================
# Figure 3A: Color quality score of lettuce and bell pepper
# =============================================================================
#
# This script generates Figure 3A, a heatmap showing colour quality scores (1-9) of lettuce and bell pepper
# components in single-component and mixed vegetable products.
#
# Required input: Experimental Excel datasets containing colour quality scores and statistical grouping letters
# The datasets are not included in this repository.
#
# =============================================================================


# 1. Packages ----------------------------------------------------------------

library(ggplot2)
library(dplyr)
library(tidyr)
library(readxl)
library(ggh4x)
library(ragg)


# 2. Data preparation --------------------------------------------------------

# Storage days
storage_days <- c(1, 4, 5, 6, 7, 8, 11, 13, 15)


# 2.1 Lettuce colour ---------------------------------------------------------

lettuce_data <- read_excel("Data/lettuce color.xlsx")

lettuce_stats <- read_excel(
  "Statistics results/lettuce_color.xlsx"
)

df_L_color_heatmap <- lettuce_data %>%
  pivot_longer(
    cols = c(
      L100,
      L50_P50,
      L50_T50,
      L50_P25_T25
    ),
    names_to = "Product",
    values_to = "value"
  ) %>%
  group_by(Product, Day) %>%
  summarise(
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    lettuce_stats %>%
      select(Product, Day, letter),
    by = c("Product", "Day")
  ) %>%
  mutate(
    Day = factor(Day, levels = storage_days),
    Commodity = "Lettuce\ncomponent"
  )


# 2.2 Bell pepper colour ----------------------------------------------------

pepper_data <- read_excel("Data/bell pepper color.xlsx")

pepper_stats <- read_excel(
  "Statistics results/bell pepper_color.xlsx"
)

df_P_color_heatmap <- pepper_data %>%
  pivot_longer(
    cols = c(
      P100,
      L50_P50,
      L50_P25_T25
    ),
    names_to = "Product",
    values_to = "value"
  ) %>%
  group_by(Product, Day) %>%
  summarise(
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  left_join(
    pepper_stats %>%
      select(Product, Day, letter),
    by = c("Product", "Day")
  ) %>%
  mutate(
    Day = factor(Day, levels = storage_days),
    Commodity = "Bell pepper\ncomponent"
  )


# 3. Combine datasets --------------------------------------------------------

heatmap_data <- bind_rows(
  df_L_color_heatmap,
  df_P_color_heatmap
)

# Define product and commodity order
heatmap_data <- heatmap_data %>%
  mutate(
    Product = factor(
      Product,
      levels = rev(c(
        "L100",
        "P100",
        "L50_P50",
        "L50_T50",
        "L50_P25_T25"
      ))
    ),
    Commodity = factor(
      Commodity,
      levels = c(
        "Lettuce\ncomponent",
        "Bell pepper\ncomponent"
      )
    ),
    label = ifelse(
      is.na(mean),
      "",
      sprintf("%.1f", mean)
    )
  )


# 4. Create combined heatmap -------------------------------------------------

p_color <- ggplot(
  heatmap_data,
  aes(
    x = Day,
    y = Product,
    fill = mean
  )
) +
  
  geom_tile(
    colour = "white",
    linewidth = 0.3
  ) +
  
  geom_text(
    aes(label = label),
    size = 2.8,
    lineheight = 0.9
  ) +
  
  geom_text(
    aes(label = letter),
    fontface = "bold",
    size = 2.2,
    colour = "black",
    nudge_x = 0.32,
    nudge_y = 0.32
  ) +
  
  facet_grid2(
    Commodity ~ .,
    scales = "free_y",
    space = "free_y",
    switch = "y",
    
    strip = strip_themed(
      background_y = list(
        element_rect(
          fill = "#BFE8DC",
          colour = "black"
        ),
        element_rect(
          fill = "#F8E0A6",
          colour = "black"
        )
      )
    )
  ) +
  
  scale_fill_gradientn(
    colours = c(
      "#FFFFFF",
      "#DCEAF7",
      "#9ECAE1",
      "#4292C6",
      "#2171B5"
    ),
    limits = c(1, 9),
    breaks = c(1, 3, 5, 7, 9),
    na.value = "grey90",
    name = "Color\n(score)"
  ) +
  
  guides(
    fill = guide_colourbar(
      barheight = grid::unit(3, "cm"),
      barwidth = grid::unit(0.3, "cm")
    )
  ) +
  
  labs(
    x = "Storage time (days)",
    y = NULL
  ) +
  
  theme_bw(base_size = 9) +
  
  theme(
    panel.grid = element_blank(),
    
    panel.spacing.y = grid::unit(0.4, "cm"),
    
    strip.text.y = element_text(
      face = "bold",
      size = 9,
      colour = "black"
    ),
    
    strip.placement = "outside",
    
    axis.text.x = element_text(
      face = "bold",
      size = 8,
      colour = "black"
    ),
    
    axis.text.y = element_text(
      face = "bold",
      size = 8,
      colour = "black"
    ),
    
    axis.title.x = element_text(
      face = "bold",
      size = 9
    ),
    
    legend.title = element_text(
      face = "bold",
      size = 8
    ),
    
    legend.text = element_text(
      size = 7
    )
  )


# 5. Display figure ----------------------------------------------------------

print(p_color)


# 6. Export figure -----------------------------------------------------------

ggsave(
  ""Figures/Figure_3A_color_heatmap.png",
  plot = p_color,
  device = ragg::agg_png,
  dpi = 900,
  width = 8,
  height = 7,
  units = "cm"
)
