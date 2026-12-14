# =============================================================================
# Figure 5: Exudate volume
# =============================================================================
# This script generates Figure 5, showing exudate volume during storage of bell
# pepper and bell pepper-containing salad mixes
#
# Required input: Experimental Excel dataset.
# The dataset are not included in this repository.
# =============================================================================

library(ggplot2)
library(dplyr)
library(tidyr)
library(readxl)
library(ragg)


exudate_volume <- read_excel(
  "Data/Bell pepper exudate volume.xlsx"
)


df_long <- exudate_volume %>%
  pivot_longer(
    cols = c(
      P100,
      L50_P50,
      L50_P25_T25
    ),
    names_to = "Product",
    values_to = "value"
  )


df_summary <- df_long %>%
  group_by(Product, Day) %>%
  summarise(
    mean = mean(value, na.rm = TRUE),
    sd = sd(value, na.rm = TRUE),
    .groups = "drop"
  )

df_summary$Product <- factor(
  df_summary$Product,
  levels = c(
    "P100",
    "L50_P50",
    "L50_P25_T25"
  )
)

product_colors <- c(
  P100 = "#E69F00",
  L50_P50 = "#0072B2",
  L50_P25_T25 = "#000000"
)

product_shapes <- c(
  P100 = 17,       
  L50_P50 = 2,     
  L50_P25_T25 = 8    
)

exudate_volume <- ggplot(
  df_summary,
  aes(
    x = Day,
    y = mean,
    colour = Product,
    group = Product,
    shape = Product
  )
) +

  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +
  geom_errorbar(
    aes(
      ymin = pmax(mean - sd, 0),
      ymax = mean + sd
    ),
    width = 0.2,
    linewidth = 0.4
  ) +

  scale_colour_manual(
    values = product_colors,
    name = NULL
  ) +
  
  scale_shape_manual(
    values = product_shapes,
    name = NULL
  ) +
  scale_x_continuous(breaks = c(0,2,4,6,8)
  ) +
  labs(
    x = "Storage time (days)",
    y = "Exudate volume (mL)"
  ) +

  theme_bw(base_size = 14) +
  theme(
    legend.position = "top",
    legend.title = element_blank(),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(colour = "black")
  )


print(exudate_volume)


ggsave("Figures/Figure5_exudate volume.png",
       plot = exudate_volume,
       device = ragg::agg_png,
       dpi = 900,
       width = 9.5,
       height = 7,
       units = "cm")
