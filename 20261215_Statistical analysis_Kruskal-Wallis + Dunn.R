# =============================================================================
# Statistical analysis: Kruskal-Wallis
# =============================================================================
# This script provides a representative example of the statistical
# analysis applied to the experimental data.
#
# The example evaluates bell pepper texture (scores 1-9) measured in
# single-component and mixed vegetable products during MAP storage.
#
# Statistical analysis:
# - Kruskal-Wallis test
# - Dunn's post hoc pairwise comparisons with Benjamini–Hochberg (BH) adjustment
# - Compact letter display for significance grouping 
#
# The same analytical workflow was applied separately to other
# measured parameters and storage days, where appropriate.
#
# Required input:
# The script requires an experimental Excel dataset containing
# separate worksheets for individual storage days.
# The original experimental dataset is not included in this repository.
#
# =============================================================================



library(readxl)
library(dplyr)
library(tidyr)
library(rcompanion)
library(writexl)


day <- "D1"

df <- read_excel(
  "Data/Data for statistics/P_texture_days.xlsx",
  sheet = day
)

df_long <- df %>%
  pivot_longer(
    cols = c(
      P100,
      L50_P50,
      L50_P25_T25
    ),
    names_to = "Product",
    values_to = "P_texture"
  ) %>%
  filter(!is.na(P_texture))


df_long$Product <- factor(
  df_long$Product,
  levels = c(
    "P100",
    "L50_P50",
    "L50_P25_T25"
  )
)


kw <- kruskal.test(
  P_texture ~ Product,
  data = df_long
)

kw


dunn <- df_long %>%
  rstatix::dunn_test(
    P_texture ~ Product,
    p.adjust.method = "BH"
  )

dunn$Comparison <- paste(
  dunn$group1,
  dunn$group2,
  sep = "-"
)
dunn %>%
  select(group1, group2, p, p.adj)

letters_day <- cldList(
  p.adj ~ Comparison,
  data = dunn
)

letters_day$Group <- gsub("^P1$", "P100", letters_day$Group)
letters_day$Group <- gsub("^L5P5$", "L50_P50", letters_day$Group)
letters_day$Group <- gsub("^L5P25_T25$", "L50_P25_T25", letters_day$Group)

summary_table <- df_long %>%
  group_by(Product) %>%
  summarise(
    Mean = mean(P_texture),
    SD = sd(P_texture),
    Median = median(P_texture),
    n = n(),
    .groups = "drop"
  )

summary_table

summary_table2 <- summary_table %>%
  left_join(
    letters_day,
    by = c("Product" = "Group")
  ) %>%
  mutate(
    Day = day,
    Result = sprintf(
      "%.1f ± %.1f %s",
      Mean,
      SD,
      Letter
    )
  )

summary_table2

write_xlsx(
  summary_table2,
  file.path(
    "Statistics results",
    "P_texture",
    "Mean+std+letter",
    paste0(day, "_P_texture_statistics table.xlsx")
  )
)