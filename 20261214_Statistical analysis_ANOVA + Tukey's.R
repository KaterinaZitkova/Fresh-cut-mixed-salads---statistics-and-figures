# =============================================================================
# Statistical analysis: One-way ANOVA
# =============================================================================
# This script provides a representative example of the statistical
# analysis applied to the experimental data.
#
# The example uses oxygen concentration (kPa) measured in
# single-component and mixed vegetable products during MAP storage.
#
# Statistical analysis:
# - One-way analysis of variance (ANOVA)
# - Shapiro-Wilk test for normality of residuals
# - Levene's test for homogeneity of variances
# - Tukey-adjusted pairwise comparisons
# - Compact letter display for significance grouping
#
# The same analytical workflow was applied separately to other
# measured parameters and storage days, where appropriate.
#
# Required input:
# Experimental Excel dataset (e.g. oxygen concentration data with sheets for each storage day).
# The dataset is not included in this repository.
#
# =============================================================================
library(readxl)
library(dplyr)
library(tidyr)
library(car)
library(emmeans)
library(multcomp)
library(multcompView)
library(writexl)

day <- "D1"

df <- read_excel(
  "Data/Data for statistics/O2_days.xlsx",
  sheet = day
)

df_long <- df %>%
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
    values_to = "o2"
  ) %>%
  filter(!is.na(o2))


df_long$Product <- factor(
  df_long$Product,
  levels = c(
    "L100",
    "P100",
    "T100",
    "L50_P50",
    "L50_T50",
    "L50_P25_T25"
  )
)

model <- aov(
  o2 ~ Product,
  data = df_long
)

summary(model)


shapiro_result <- shapiro.test(residuals(model))

levene_result <- leveneTest(
  o2 ~ Product,
  data = df_long
)

assumptions <- data.frame(
  Day = day,
  Shapiro_p = shapiro_result$p.value,
  Levene_p = levene_result$`Pr(>F)`[1]
)

par(mfrow = c(2,2))
plot(model)
par(mfrow = c(1,1))


emm <- emmeans(
  model,
  "Product"
)

emm


pairs(
  emm,
  adjust = "tukey"
)


letters_day <- cld(
  emm,
  Letters = c("a", "b", "c", "d", "e", "f")
)

letters_day


summary_table <- df_long %>%
  group_by(Product) %>%
  summarise(
    Mean = mean(o2),
    SD = sd(o2),
    n = n(),
    .groups = "drop"
  )

summary_table

letters_clean <- as.data.frame(letters_day) %>%
  dplyr::select(Product, .group)


summary_table2 <- summary_table %>%
  left_join(letters_clean, by = "Product") %>%
  mutate(
    Day = day,
    Result = sprintf(
      "%.1f ± %.1f %s",
      Mean,
      SD,
      trimws(.group)
    )
  )


write_xlsx(
  summary_table2,
  file.path("Statistics results", "o2",
  paste0(day, "_o2_statistics table.xlsx")
))
