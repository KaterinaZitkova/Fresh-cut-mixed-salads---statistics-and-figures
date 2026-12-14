# =============================================================================
# Figure 2: Overall visual quality and relative product height
# =============================================================================
#
# This script generates Figure 2, showing changes in overall visual quality (OVQ) and relative product height
# during storage for single-component and mixed products.
#
# The script calculates treatment means, standard deviations,
# and theoretical additive behavior based on weighted
# averages of individually stored components.
#
# Required input: Experimental Excel datasets.
# The datasets are not included in this repository.
# =============================================================================
library(patchwork)
library(ggplot2)
library(dplyr)
library(tidyr)
library(ragg)
library(readxl)

#=======================
# 1. OVQ
#======================

OVQ_data <- read_excel("Data/OVQ.xlsx")

df_long <- OVQ_data %>%
  pivot_longer(
    cols = c(
      L100,
      P100,
      T100,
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

df_summary <- df_summary %>%
  mutate(
    Facet = case_when(Product %in% c("L100", "P100", "T100") ~ "Single\ncomponents",
                      Product == "L50_P50" ~ "L50_P50",
                      Product == "L50_T50" ~ "L50_T50",
                      Product == "L50_P25_T25" ~ "L50_P25_T25")
  )

facet_order <- c(
  "Single\ncomponents",
  "L50_P50",
  "L50_T50",
  "L50_P25_T25"
)

df_summary$Facet <- factor(
  df_summary$Facet,
  levels = facet_order
)


pure_wide <- df_summary %>%
  filter(Product %in% c("L100", "P100", "T100")) %>%
  dplyr::select(Day, Product, mean) %>%
  pivot_wider(
    names_from = Product,
    values_from = mean
  )

expected_lines <- bind_rows(
  
  pure_wide %>%
    transmute(
      Day,
      mean = 0.5 * L100 + 0.5 * P100,
      Facet = "L50_P50"
    ),
  
  pure_wide %>%
    transmute(
      Day,
      mean = 0.5 * L100 + 0.5 * T100,
      Facet = "L50_T50"
    ),
  
  pure_wide %>%
    transmute(
      Day,
      mean = 0.5 * L100 +
        0.25 * P100 +
        0.25 * T100,
      Facet = "L50_P25_T25"
    )
  
)

expected_lines$Facet <- factor(
  expected_lines$Facet,
  levels = facet_order
)

expected_lines$Reference <- "Theoretical additive behavior"

product_colors <- c(
  L100 = "#009E73",      
  P100 = "#E69F00",     
  T100 = "#d55e00",      
  L50_P50 = "#0072b2",   
  L50_T50 = "#CC79A7",    
  L50_P25_T25 = "#000000" 
)

product_shapes <- c(
  L100 = 15,        
  P100 = 17,       
  T100 = 16,        
  L50_P50 = 2,     
  L50_T50 = 1,      
  L50_P25_T25 = 8    
)


p <- ggplot() +

geom_line(
  data = expected_lines,
  aes(
    x = Day,
    y = mean,
    group = Facet,
    linetype = Reference
  ),
  color = "grey40",
  linewidth = 1
) +

geom_line(
  data = df_summary,
  aes(
    x = Day,
    y = mean,
    colour = Product,
    group = Product
  ),
  linewidth = 0.8
) +
  geom_point(
    data = df_summary,
    aes(
      x = Day,
      y = mean,
      colour = Product,
      shape = Product
    ),
    size = 1.5,
    stroke = 0.7
  ) +

geom_errorbar(
  data = df_summary,
  aes(
    x = Day,
    ymin = pmax(mean - sd, 0),
    ymax = mean + sd,
    colour = Product
  ),
  width = 0.2,
  linewidth = 0.4
) +
  

facet_wrap(
  ~Facet,
  ncol = 4
) +
  labs(
    x = "Storage time (days)",
    y = "OVQ (1-9)"
  ) +
  scale_y_continuous(
    limits = c(1, 9),
    breaks = c(1,3,5,7,9)
  ) +
  scale_color_manual(
    values = product_colors,
    breaks = c("L100", "P100", "T100")
  ) +
  scale_shape_manual(
    values = product_shapes,
    breaks = c("L100", "P100", "T100")
  ) +
  scale_fill_manual(
    values = product_colors,
    guide = "none"
  ) +
  scale_linetype_manual(
    values = c(
      "Theoretical additive behavior" = "dashed"
    ),
    name = NULL
  ) +
  theme_bw(base_size = 14) +
  guides(
    colour = guide_legend(order = 1),
    shape = guide_legend(order = 1),
    linetype = guide_legend(order = 2)
  )+
  theme(
    legend.position = "top",
    legend.direction = "horizontal",
    legend.box = "horizontal",
    legend.justification = "left",
    legend.title = element_blank(),
    legend.key.width = unit(1.0, "cm"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    strip.background = element_rect(
      fill = "grey90",
      colour = "black"
    ),
    strip.text = element_text(
      face = "bold",
      size = 12
    ),
    axis.title.x = element_text(
      face = "bold"
    ),
    axis.title.y = element_text(face = "bold"),
    axis.text.x = element_text(
      colour = "black",
      face = "bold"
    ),
    axis.text.y = element_text(
      colour = "black",
      face = "bold"
    ))

p_OVQ<-p


#=======================
# 2. Product height
#======================


height_data <- read_excel("Data/product height.xlsx")

df_long <- height_data %>%
  pivot_longer(
    cols = c(
      L100,
      P100,
      T100,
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

df_summary <- df_summary %>%
  mutate(
    Facet = case_when(Product %in% c("L100", "P100", "T100") ~ "Single\ncomponents",
                      Product == "L50_P50" ~ "L50_P50",
                      Product == "L50_T50" ~ "L50_T50",
                      Product == "L50_P25_T25" ~ "L50_P25_T25")
  )

facet_order <- c(
  "Single\ncomponents",
  "L50_P50",
  "L50_T50",
  "L50_P25_T25"
)

df_summary$Facet <- factor(
  df_summary$Facet,
  levels = facet_order
)



product_colors <- c(
  L100 = "#009E73",      
  P100 = "#E69F00",    
  T100 = "#d55e00",      
  L50_P50 = "#0072b2",   
  L50_T50 = "#CC79A7",    
  L50_P25_T25 = "#000000" 
)


product_shapes <- c(
  L100 = 15,        
  P100 = 17,       
  T100 = 16,       
  L50_P50 = 2,     
  L50_T50 = 1,     
  L50_P25_T25 = 8    
)


p <- ggplot() +
  

geom_line(
  data = df_summary,
  aes(
    x = Day,
    y = mean,
    colour = Product,
    group = Product
  ),
  linewidth = 0.8
) +
  geom_point(
    data = df_summary,
    aes(
      x = Day,
      y = mean,
      colour = Product,
      shape = Product
    ),
    size = 1.5,
    stroke = 0.7
  ) +

geom_errorbar(
  data = df_summary,
  aes(
    x = Day,
    ymin = pmax(mean - sd, 0),
    ymax = mean + sd,
    colour = Product
  ),
  width = 0.2,
  linewidth = 0.4
) +
  

facet_wrap(
  ~Facet,
  ncol = 4
) +
  labs(
    x = "Storage time (days)",
    y = "Relative height (%)"
  ) +
  scale_y_continuous(
    breaks = c(0, 20, 40, 60, 80, 100),
    limits = c(40, 117)
  ) +
  scale_color_manual(
    values = product_colors,
    breaks = c("L100", "P100", "T100")
  ) +
  scale_shape_manual(
    values = product_shapes,
    breaks = c("L100", "P100", "T100")
  ) +
  scale_fill_manual(
    values = product_colors,
    guide = "none"
  ) +
  scale_linetype_manual(
    values = c(
      "Theoretical additive behavior" = "dashed"
    ),
    name = NULL
  ) +
  theme_bw(base_size = 14) +
  guides(
    colour = guide_legend(order = 1),
    shape = guide_legend(order = 1),
    linetype = guide_legend(order = 2)
  )+
  theme(
    legend.position = "top",
    legend.direction = "horizontal",
    legend.box = "horizontal",
    legend.justification = "left",
    legend.title = element_blank(),
    legend.key.width = unit(1.0, "cm"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    strip.background = element_rect(
      fill = "grey90",
      colour = "black"
    ),
    strip.text = element_text(
      face = "bold",
      size = 12
    ),
    axis.title.x = element_text(
      face = "bold"
    ),
    axis.title.y = element_text(face = "bold"),
    axis.text.x = element_text(
      colour = "black",
      face = "bold"
    ),
    axis.text.y = element_text(
      colour = "black",
      face = "bold"
    ))

p_height<-p

#=======================
# 3.Combined OVQ + height
#======================

p_height <- p_height +
  theme(
    strip.text = element_blank()
  )

p_OVQ <- p_OVQ +
  labs(x = NULL)+
theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())

p_height <- p_height +
  theme(legend.position = "none")

common_x <- scale_x_continuous(
  breaks = c(0, 5, 10, 15),
  limits = c(0, 15)
)
p_OVQ <- p_OVQ + common_x
p_height <- p_height + common_x

Figure_2 <-
  p_OVQ  /
  p_height

print(Figure_2)

ggsave("Figure_2_OVQ,product_height.png",
       plot = Figure_2,
       device = ragg::agg_png,
       dpi = 900,
       width = 19,
       height = 12,
       units = "cm")
