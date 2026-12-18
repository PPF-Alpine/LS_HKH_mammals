#----------------------------------------------------------------------------------------#
# Plot species assessed nationally and globally
#----------------------------------------------------------------------------------------#

library(dplyr)
library(ggplot2)

# Load configuration file (packages, functions, data_storage_path)
source(here::here("R/00_Config_file.R"))


#----------------------------------------------------------#
# CLEAN ASSESSMENT CODES
#----------------------------------------------------------#
species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list",
    "species_list_HKH_mammals_ANALYSES.xlsx"
  )
)


species_list <- species_list |>
  mutate(
    across(
      c(status_code_global, status_code_national),
      ~ {
        x <- toupper(trimws(as.character(.x)))
        
        case_when(
          is.na(x) | x %in% c("", "NA", "N/A") ~ NA_character_,
          x %in% c("NE", "NE/NA") ~ "NE/NA",
          TRUE ~ x)}))

#----------------------------------------------------------#
# GLOBAL ASSESSMENTS
#----------------------------------------------------------#

global_plot_df <- species_list |>
  mutate(status = coalesce(status_code_global, "NE/NA")) |>
  distinct(species_id, status) |>
  count(status, name = "n_species") |>
  mutate(group = "Global IUCN")

#----------------------------------------------------------#
# NATIONAL ASSESSMENTS BY COUNTRY
#----------------------------------------------------------#

national_plot_df <- species_list |>
  filter(
    !is.na(country_nat_ass),
    !is.na(status_code_national)
  ) |>
  distinct(species_id, country_nat_ass, status_code_national) |>
  count(
    country_nat_ass,
    status_code_national,
    name = "n_species"
  ) |>
  rename(
    group = country_nat_ass,
    status = status_code_national)

#----------------------------------------------------------#
# SPECIES WITHOUT ANY NATIONAL ASSESSMENT
#----------------------------------------------------------#

# Count a species only if all its national assessment codes are missing.
national_unassessed_df <- species_list |>
  group_by(species_id) |>
  summarise(
    assessed = any(
      !is.na(status_code_national) &
        status_code_national != "NE/NA"
    ),
    .groups = "drop"
  ) |>
  summarise(n_species = sum(!assessed)) |>
  mutate(
    group = "No national assessment",
    status = "NE/NA")

#----------------------------------------------------------#
# GLOBAL ASSESSMENTS
#----------------------------------------------------------#

# Use the available global code; otherwise assign NE/NA.
global_plot_df <- species_list |>
  group_by(species_id) |>
  summarise(
    status = first(
      status_code_global[!is.na(status_code_global)],
      default = "NE/NA"
    ),
    .groups = "drop"
  ) |>
  count(status, name = "n_species") |>
  mutate(group = "Global IUCN")

#----------------------------------------------------------#
# COMBINE AND SET FACTOR LEVELS
#----------------------------------------------------------#

status_levels <- c(
  "RE", "CR", "EN", "VU", "NT", "LC", "DD", "NE/NA"
)

group_levels <- c(
  "Afghanistan",
  "Bangladesh",
  "Bhutan",
  "China",
  "India",
  "Nepal",
  "Pakistan",
  "Myanmar",
  "No national assessment",
  "Global IUCN"
)

plot_df <- bind_rows(
  national_plot_df,
  national_unassessed_df,
  global_plot_df
) |>
  mutate(
    status = factor(status, levels = status_levels),
    group = factor(group, levels = group_levels)
  )

#----------------------------------------------------------#
# AXIS LABELS
#----------------------------------------------------------#

country_labels <- c(
  "Afghanistan" = "Afghanistan\n(CAMP; 2002-2003)",
  "Bangladesh"  = "Bangladesh\n(2015)",
  "Bhutan"      = "Bhutan\n(CAMP; 2002-2003)",
  "China"       = "China\n(2015)",
  "India"       = "India\n(2017)",
  "Nepal"       = "Nepal\n(2011)",
  "Pakistan"    = "Pakistan\n(2003)",
  "Myanmar"     = "Myanmar\n(no ref in CAMP; 2002-2003)",
  "Global IUCN" = "Global IUCN",
  "No national assessment" = "No national\nassessment"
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
    width = 0.75,
    position = position_stack(reverse = FALSE),
    colour = "grey35",
    linewidth = 0.2
  ) +
  scale_x_discrete(
    drop = FALSE,
    labels = country_labels
  ) +
  scale_y_continuous(
    breaks = seq(0, 600, by = 100)
  ) +
  scale_fill_viridis_d(
    option = "inferno",
    drop = FALSE,
    na.translate = FALSE
  )+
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

#----------------------------------------------------------#
# save plots
#----------------------------------------------------------#

output_dir <- file.path(data_storage_path,"MS_FIG_TABL/Figures")

ggsave(
  filename = file.path(output_dir, "FIG_04_threat_assessments.png"),
  plot = p_assessments,
  width = 8,
  height = 5,
  dpi = 400)

ggsave(
  filename = file.path(output_dir, "FIG_04_threat_assessments.jpeg"),
  plot = p_assessments,
  width = 8,
  height = 5,
  dpi = 400)

ggsave(
  filename = file.path(output_dir, "FIG_04_threat_assessments.pdf"),
  plot = p_assessments,
  width = 8,
  height = 5,
  dpi = 400)

bind_rows(
  national_plot_df,
  national_unassessed_df,
  global_plot_df
) |>
  filter(is.na(status) | !status %in% status_levels)
