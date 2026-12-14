# =============================================================================
# Figure 4_Titratable acidity of lettuce
# =============================================================================
#
# This script generates upper left panel for Figure 4, showing titratable acidity of lettuce in single-component and mixed vegetable products.
#
# Required input: Experimental Excel datasets containing lettuce titratable acidity
# The datasets are not included in this repository.
#
# =============================================================================

library(ggplot2)
library(dplyr)
library(tidyr)
library(ragg)
library(readxl)


L_TA <- read_excel("Data/Lettuce_titratable acidity.xlsx")

df_long <- L_TA %>%
pivot_longer(
cols = c(
L100,
L50_P50,
L50_T50,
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


product_colors <- c(
  L100 = "#009E73",
  P100 = "#E69F00",
  L50_P50 = "#0072B2",
  L50_P25_T25 = "#000000",
  L50_T50 = "#CC79A7"
)
product_shapes <- c(
  L100 = 15,        
  P100 = 17,       
  T100 = 16,        
  L50_P50 = 2,     
  L50_T50 = 1,      
  L50_P25_T25 = 8    
)
master_breaks <- c(
  "L100",
  "P100",
  "L50_P50",
  "L50_T50",
  "L50_P25_T25"
)

master_labels <- c(
  "L100" = "L100",
  "P100" = "P100",
  "L50_P50" = "L50_P50",
  "L50_T50" = "L50_T50",
  "L50_P25_T25" = "L50_P25_T25"
  
)


p_TA_L <- ggplot(
  df_summary,
  aes(
    x = Day,
    y = mean,
    colour = Product,
    group = Product,
    shape=Product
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
      limits = master_breaks,
      labels = master_labels
    ) + 
  
  scale_shape_manual(     
    values = product_shapes,
    limits = master_breaks,
    labels = master_labels
  ) +
  
  scale_x_continuous(
    breaks = c(0, 5, 10, 15),
    limits = c(0, 15)
  )+
  scale_y_continuous(
    limits = c(0, 0.35)
  )+
  labs(
    x = "Storage time (days)",
    y = "TA (% citric acid eq.)",
    colour = NULL
  ) +
  theme_bw(base_size = 14) +
  theme(
    legend.position = "top",
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    axis.title = element_text(face = "bold"),
    axis.text = element_text(colour = "black")
  )

print(p_TA_L)


