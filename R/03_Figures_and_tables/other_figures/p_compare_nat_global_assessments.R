library(tidyverse)
library(ggplot2)
library(patchwork)
library(scales)

#----------------------------------------------------------------------------------------#
# Plot upgrade and downgrade of species assessed nationally and globally ----
#----------------------------------------------------------------------------------------#
rl_comp<-read.csv(paste0(data_storage_path,"Datasets/species_list/rl_assessments/national_global_threat_comparison.csv"))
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
    "Not comparable / not assessed"
  )
)

#-----------------------------#
# all categories, proportions
#-----------------------------#

p_rl_change_all_prop <- ggplot(plot_df, aes(x = country_nat_ass, y = prop, fill = rl_change)) +
  geom_col(color = "black", width = 0.8) +
  scale_y_continuous(labels = scales::percent) +
  labs(
    x = "Country",
    y = "Proportion of species",
    fill = "National vs global status"
  ) +
  theme_bw() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid.major.x = element_blank()
  )

p_rl_change_all_prop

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
  scale_fill_viridis_d(
    option = "inferno"
  ) +
  labs(
    x = NULL,
    y = "species",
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
# Prepare data: only upgrade, downgrade, same
#-----------------------------#

plot_simple <- rl_comp |>
  filter(rl_change %in% c("Upgraded nationally", "Downgraded nationally","Same category")) |>
  group_by(country_nat_ass, rl_change) |>
  summarise(n = n(), .groups = "drop") |>
  group_by(country_nat_ass) |>
  mutate(prop = n / sum(n)) |>
  ungroup()

#-----------------------------#
#simple categories, proportions
#-----------------------------#

p_rl_change_simple_prop <- ggplot(plot_simple, aes(x = country_nat_ass, y = prop, fill = rl_change)) +
  geom_col(
    width = 0.6,
    color = "grey30",
    linewidth = 0.1
  ) +
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    expand = expansion(mult = c(0, 0.05))
  ) +
  scale_fill_viridis_d(
    option = "inferno",
    direction = -1,
    end = 0.9
  ) +
  labs(
    x = NULL,
    y = "Proportion of assessed species",
    fill = "Directional change"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "right"
  )

p_rl_change_simple_prop

#-----------------------------#
# simple categories, counts
#-----------------------------#

p_rl_change_simple_n <- ggplot(plot_simple, aes(x = country_nat_ass, y = n, fill = rl_change)) +
  geom_col(
    width = 0.6,
    color = "grey30",
    linewidth = 0.1
  ) +
  scale_fill_viridis_d(
    option = "inferno",
  ) +
  labs(
    x = NULL,
    y = "n of assessed species",
    fill = "Directional change"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    legend.position = "right"
  )

p_rl_change_simple_n

#-----------------------------#
# Save plots
#-----------------------------#

output_dir <- file.path(
  data_storage_path,
  "Output",
  "threat_assessments"
)


ggsave(
  filename = file.path(output_dir, "p_rl_change_all_n.png"),
  plot = p_rl_change_all_n,
  width = 8,
  height = 5,
  dpi = 300
)

