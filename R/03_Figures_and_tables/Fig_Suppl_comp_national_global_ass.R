library(tidyverse)
library(ggplot2)
library(patchwork)
library(scales)

#----------------------------------------------------------------------------------------#
# Plot upgrade and downgrade of species assessed nationally and globally ----
#----------------------------------------------------------------------------------------#


source(here::here("R/00_Config_file.R"))

rl_comp<-read.csv(file.path(data_storage_path, "Datasets/species_list/rl_assessments/national_global_threat_comparison.csv"))

#-----------------------------#
# Prepare data: all categories
#-----------------------------#

plot_df <- rl_comp |>
  filter(country_nat_ass != "NA") |>
  group_by(country_nat_ass, rl_change) |>
  summarise(n = n(), .groups = "drop")

plot_df <- plot_df |>
  group_by(country_nat_ass) |>
  mutate(prop = n / sum(n)) |>
  ungroup()

plot_df$rl_change <- factor(
  plot_df$rl_change,
  levels = c(
    "Upgraded nationally",
    "Same category",
    "Downgraded nationally",
    "Data deficient nationally",
    "Data deficient globally",
    "Data deficient both",
    "Not comparable"
  )
)

#-----------------------------#
# all categories, counts
#-----------------------------#

p_rl_change_all_n <- ggplot(plot_df, aes(x = country_nat_ass, y = n, fill = rl_change)) +
  geom_col(color = "black", width = 0.6, linewidth = 0.1) +
  scale_x_discrete(
    labels = \(x) gsub(
      "South Asian CAMP, no ref to country",
      "South Asian CAMP,\nno ref to country",
      x
    )
  ) +
  scale_fill_manual(
    values = c(
      "Upgraded nationally"       = "#C4512D",
      "Same category"             = "#E0E0E0",
      "Downgraded nationally"     = "#3678A8",
      "Data deficient nationally" = "#DDCBE7",
      "Data deficient globally"   = "#AB89BD",
      "Data deficient both"       = "#654477",
      "Not comparable"           = "grey30"
    )
  ) +
  labs(
    x = NULL,
    y = "Species assessments",
    fill = "National vs global status"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid = element_blank(),
    legend.position = "right",
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1
    )
  )

p_rl_change_all_n




#-----------------------------#
# Save plots
#-----------------------------#

output_dir <- file.path(
  data_storage_path,
  "MS_FIG_TABL/Figures"
)


ggsave(
  filename = file.path(output_dir, "Suppl_Fig_3_glob_nat.png"),
  plot = p_rl_change_all_n,
  width = 8,
  height = 5,
  dpi = 300
)

