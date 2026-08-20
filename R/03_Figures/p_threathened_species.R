#----------------------------------------------------------------------------------------#
# Plot species assessed nationally and globally
#----------------------------------------------------------------------------------------#

library(dplyr)
library(ggplot2)

species_list <- read.csv(
  paste0(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.csv"
  )
)

#----------------------------------------------------------#
# NATIONAL ASSESSMENTS
#----------------------------------------------------------#

national_plot_df <- species_list |>
  filter(
    !is.na(country_nat_ass),
    !is.na(status_code_national)
  ) |>
  distinct(
    species_id,
    country_nat_ass,
    status_code_national
  ) |>
  count(
    country_nat_ass,
    status_code_national,
    name = "n_species"
  ) |>
  rename(
    group = country_nat_ass,
    status = status_code_national
  )


#----------------------------------------------------------#
# GLOBAL IUCN ASSESSMENTS
#----------------------------------------------------------#

global_plot_df <- species_list |>
  filter(!is.na(status_code_global)) |>
  distinct(
    species_id,
    status_code_global
  ) |>
  count(
    status_code_global,
    name = "n_species"
  ) |>
  mutate(
    group = "Global IUCN"
  ) |>
  rename(
    status = status_code_global
  )


#----------------------------------------------------------#
# COMBINE
#----------------------------------------------------------#

plot_df <- bind_rows(
  national_plot_df,
  global_plot_df
)


#----------------------------------------------------------#
# FACTOR LEVELS
#----------------------------------------------------------#

# threat categories:
# CR at bottom of stacked bars, NE at top
status_levels <- c(
  "CR",
  "EN",
  "VU",
  "NT",
  "LC",
  "DD",
  "NE"
)

# explicit country order
# Myanmar is included even though it has no national assessment data
group_levels <- c(
  "Afghanistan",
  "Bangladesh",
  "Bhutan",
  "China",
  "India",
  "Nepal",
  "Pakistan",
  "Myanmar",
  "Global IUCN"
)


plot_df <- plot_df |>
  mutate(
    status = factor(
      status,
      levels = status_levels
    ),
    group = factor(
      group,
      levels = group_levels
    )
  ) |>
  filter(!is.na(status))


#----------------------------------------------------------#
# AXIS LABELS
#----------------------------------------------------------#

country_labels <- c(
  "Afghanistan" = "Afghanistan\n(CAMP)",
  "Bangladesh"  = "Bangladesh",
  "Bhutan"      = "Bhutan\n(CAMP)",
  "China"       = "China",
  "India"       = "India",
  "Nepal"       = "Nepal",
  "Pakistan"    = "Pakistan",
  "Myanmar"     = "Myanmar\n(no ref in CAMP)",
  "Global IUCN" = "Global IUCN"
)


#----------------------------------------------------------#
# PLOT
#----------------------------------------------------------#

p_assessments <- ggplot(
  plot_df,
  aes(
    x = group,
    y = n_species,
    fill = status
  )
) +
  geom_col(
    width = 0.75
  ) +
  scale_x_discrete(
    drop = FALSE,
    labels = country_labels
  ) +
  scale_fill_viridis_d(
    option = "inferno",
    drop = FALSE
  ) +
  labs(
    x = NULL,
    y = "Number of species",
    fill = "Assessment status"
  ) +
  theme_classic(base_size = 11) +
  theme(
    axis.text.x = element_text(
      angle = 45,
      hjust = 1,
      vjust = 1
    ),
    legend.title = element_text(
      face = "bold"
    )
  )

p_assessments


output_dir <- file.path(
  data_storage_path,
  "Output",
  "threat_assessments"
)


ggsave(
  filename = file.path(output_dir, "p_assessments.png"),
  plot = p_assessments,
  width = 8,
  height = 5,
  dpi = 300
)

