# ============================================================
# Figure 1: Package atmosphere composition
# ============================================================
#
# This script generates Figure 1, showing O2, CO2, and
# ethylene concentrations during storage of individual
# fresh-cut commodities and their mixtures.
#
# The script calculates treatment means, standard deviations,
# and theoretical additive behavior based on weighted
# averages of individually stored components.
#
# Required input: Experimental Excel datasets.
# The datasets are not included in this repository.
#
# ============================================================


#COMBINED GRAPH - O2, CO2, ETHYLENE

library(ggplot2)
library(dplyr)
library(tidyr)
library(ragg)
library(readxl)
library(patchwork)

#======================
# 1. O2 graph
#======================

# Input: Experimental oxygen dataset (not provided)
df_gas <- read_excel("Data/O2.xlsx", sheet = "kPa")

df_long <- df_gas %>%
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

product_order <- c(
  "L100",
  "P100",
  "T100",
  "L50_P50",
  "L50_T50",
  "L50_P25_T25"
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
  L100 = "#009E73",      # green
  P100 = "#E69F00",     # orange
  T100 = "#d55e00",      # pink-red
  L50_P50 = "#0072b2",   # purple
  L50_T50 = "#CC79A7",    # olive green
  L50_P25_T25 = "#000000" # black
)


product_shapes <- c(
  L100 = 15,        # square
  P100 = 17,       # triangle
  T100 = 16,        # circle
  L50_P50 = 2,     # diamond
  L50_T50 = 1,      # inverted triangle
  L50_P25_T25 = 8    # star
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
    y = expression(bold(O[bold(2)]~"(kPa)"))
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

p_O2<- p

#======================
# 2. CO2 graph
#======================


# Input: Experimental carbon dioxide dataset (not provided)
df_gas <- read_excel("Data/CO2.xlsx", sheet = "kPa")

df_long <- df_gas %>%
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

product_order <- c(
  "L100",
  "P100",
  "T100",
  "L50_P50",
  "L50_T50",
  "L50_P25_T25"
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
  L100 = "#009E73",      # green
  P100 = "#E69F00",     # orange
  T100 = "#d55e00",      # pink-red
  L50_P50 = "#0072b2",   # purple
  L50_T50 = "#CC79A7",    # olive green
  L50_P25_T25 = "#000000" # black
)


product_shapes <- c(
  L100 = 15,        # square
  P100 = 17,       # triangle
  T100 = 16,        # circle
  L50_P50 = 2,     # diamond
  L50_T50 = 1,      # inverted triangle
  L50_P25_T25 = 8    # star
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
    y = expression(bold(CO[bold(2)]~"(kPa)"))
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

p_CO2 <-p


#======================
# 3. ethylene graph
#======================

# Input: Experimental ethylene dataset (not provided)
df_gas <- read_excel("Data/Ethylene.xlsx")

df_long <- df_gas %>%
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

product_order <- c(
  "L100",
  "P100",
  "T100",
  "L50_P50",
  "L50_T50",
  "L50_P25_T25"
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
  L100 = "#009E73",      # green
  P100 = "#E69F00",     # orange
  T100 = "#d55e00",      # pink-red
  L50_P50 = "#0072b2",   # purple
  L50_T50 = "#CC79A7",    # olive green
  L50_P25_T25 = "#000000" # black
)


product_shapes <- c(
  L100 = 15,        # square
  P100 = 17,       # triangle
  T100 = 16,        # circle
  L50_P50 = 2,     # diamond
  L50_T50 = 1,      # inverted triangle
  L50_P25_T25 = 8    # star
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
    y = expression(bold(Ethylene~(mu*L~L^-1)))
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

p_C2H4 <-p



p_CO2 <- p_CO2 +
  theme(
    strip.text = element_blank(),
  )

p_C2H4 <- p_C2H4 +
  theme(
    strip.text = element_blank(),
  )


p_O2 <- p_O2 +
  labs(x = NULL)+
  theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())


p_CO2 <- p_CO2 +
  labs(x = NULL)+theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())


common_x <- scale_x_continuous(
  breaks = c(0, 5, 10, 15),
  limits = c(0, 15)
)
p_O2 <- p_O2 + common_x
p_CO2 <- p_CO2 + common_x
p_C2H4 <- p_C2H4 + common_x


final_plot <-
  (p_O2 /
     p_CO2 /
     p_C2H4) +
  plot_layout(guides = "collect") &
  theme(
    legend.position = "top",
    legend.justification = "left"
  )

print(final_plot)

ggsave("Output figure 1.png",
       plot = final_plot,
       device = ragg::agg_png,
       dpi = 900,
       width = 19,
       height = 15,
       units = "cm")

