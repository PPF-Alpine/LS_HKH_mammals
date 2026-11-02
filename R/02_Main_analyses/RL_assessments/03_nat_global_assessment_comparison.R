# Summarise global and national Red List assessments for HKH mammals.
# Compare national categories with global categories and among countries.

#----------------------------------------------------------#
# set up---
#----------------------------------------------------------#

source(here::here("R/00_Config_file.R"))

library(dplyr)
library(stringr)

#----------------------------------------------------------#
# load data ----
#----------------------------------------------------------#

species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list",
    "species_list_HKH_mammals_ANALYSES.xlsx"
  )
) |>
  select(
    species,
    country_nat_ass,
    status_code_national,
    status_summary_national,
    year_assessed_national,
    status_code_global,
    status_summary_global,
    year_assessed_global
  ) |>
  # Clean text columns only, preserving numeric assessment years.
  mutate(
    across(
      where(is.character),
      ~ {
        x <- str_trim(.x)
        replace(x, str_to_upper(x) %in% c("", "NA", "N/A", "NULL"), NA_character_)
      }
    ),
    across(
      c(status_code_national, status_code_global),
      str_to_upper
    )
  )

#----------------------------------------------------------#
# Assessment coverage and status summaries ----
#----------------------------------------------------------#

n_species <- n_distinct(species_list$species)
n_species

# Global counts: each species is counted once per status.
global_status_summary <- species_list |>
  distinct(species, status_summary_global) |>
  mutate(
    status_summary_global = coalesce(
      status_summary_global, "not assessed"
    )
  ) |>
  count(status_summary_global, name = "n_species")

global_status_summary

# Check whether any species has inconsistent global status information.
global_status_conflicts <- species_list |>
  distinct(species, status_summary_global) |>
  count(species, name = "n_statuses") |>
  filter(n_statuses > 1)

global_status_conflicts

# National counts: a species can appear in several categories
# if its status differs among countries.
national_status_summary <- species_list |>
  filter(!is.na(status_summary_national)) |>
  distinct(species, status_summary_national) |>
  count(status_summary_national, name = "n_species")

national_status_summary

# Summarise coverage per species across all available assessments.
# DD takes precedence if recorded globally or in any national assessment.
rl_full <- species_list |>
  mutate(
    global_assessed   = !is.na(status_code_global),
    national_assessed = !is.na(status_code_national),
    global_dd         = coalesce(status_code_global == "DD", FALSE),
    national_dd       = coalesce(status_code_national == "DD", FALSE)
  )

rl_full_species <- rl_full |>
  group_by(species) |>
  summarise(
    across(
      c(global_assessed, national_assessed, global_dd, national_dd),
      ~ any(.x)
    ),
    .groups = "drop"
  ) |>
  mutate(
    assessment_status = case_when(
      !global_assessed & !national_assessed ~ "Not assessed",
      global_dd | national_dd              ~ "Data deficient",
      global_assessed & national_assessed  ~ "Global + National",
      global_assessed                      ~ "Global only",
      national_assessed                    ~ "National only"
    )
  )

assessment_coverage <- rl_full_species |>
  count(assessment_status, name = "n_species") |>
  mutate(prop = n_species / sum(n_species))

assessment_coverage

# Species without an assessment at either scale.
unassessed_summary <- rl_full_species |>
  summarise(
    n_species = n(),
    n_not_assessed_globally = sum(!global_assessed),
    n_not_assessed_nationally = sum(!national_assessed)
  )

unassessed_summary

#----------------------------------------------------------#
# Compare national and global categories ----
#----------------------------------------------------------#

# Higher values indicate greater threat; DD is handled separately.
rl_levels <- c("LC" = 1, "NT" = 2, "VU" = 3, "EN" = 4, "CR" = 5, "RE" = 6)

# Each row represents a paired assessment record, not a unique species.
rl_comp <- rl_full |>
  filter(global_assessed, national_assessed) |>
  mutate(
    rl_global_num   = unname(rl_levels[status_code_global]),
    rl_national_num = unname(rl_levels[status_code_national]),
    
    rl_change = case_when(
      global_dd & national_dd ~ "Data deficient both",
      national_dd             ~ "Data deficient nationally",
      global_dd               ~ "Data deficient globally",
      
      rl_national_num > rl_global_num ~ "Upgraded nationally",
      rl_national_num < rl_global_num ~ "Downgraded nationally",
      rl_national_num == rl_global_num ~ "Same category",
      
      TRUE ~ "Not comparable"
    )
  )

# Proportions exclude categories outside the comparison scheme.
national_global_summary <- rl_comp |>
  filter(rl_change != "Not comparable") |>
  count(rl_change, name = "n_assessment_records") |>
  mutate(prop = n_assessment_records / sum(n_assessment_records))

national_global_summary

#----------------------------------------------------------#
#  Compare national assessments for different hkh countries ----
#----------------------------------------------------------#

national_assessments <- species_list |>
  filter(
    !is.na(status_code_national),
    !is.na(country_nat_ass)
  ) |>
  distinct(species, country_nat_ass, status_code_national) |>
  arrange(species, country_nat_ass, status_code_national)

species_category_comparison <- national_assessments |>
  group_by(species) |>
  summarise(
    n_countries_assessed = n_distinct(country_nat_ass),
    n_categories = n_distinct(status_code_national),
    
    countries = paste(
      sort(unique(country_nat_ass)),
      collapse = "; "
    ),
    categories = paste(
      sort(unique(status_code_national)),
      collapse = "; "
    ),
    country_category = paste(
      country_nat_ass,
      status_code_national,
      sep = ": ",
      collapse = "; "
    ),
    
    differently_assessed = n_categories > 1,
    .groups = "drop"
  )

# Inspect species with different categories across assessed countries.
species_different_categories <- species_category_comparison |>
  filter(
    n_countries_assessed >= 2,
    differently_assessed
  ) |>
  arrange(desc(n_categories), species)

species_different_categories

# Percentage among species assessed in at least two countries.
comparison_summary <- species_category_comparison |>
  filter(n_countries_assessed >= 2) |>
  summarise(
    n_species_compared = n(),
    n_differently_assessed = sum(differently_assessed),
    pct_differently_assessed = if_else(
      n_species_compared > 0,
      100 * n_differently_assessed / n_species_compared,
      NA_real_
    )
  )

comparison_summary

# Percentage among all species with a national assessment.
summary_all_assessed <- species_category_comparison |>
  summarise(
    n_species_with_assessment = n(),
    n_differently_assessed = sum(
      n_countries_assessed >= 2 & differently_assessed
    ),
    pct_of_all_assessed = if_else(
      n_species_with_assessment > 0,
      100 * n_differently_assessed / n_species_with_assessment,
      NA_real_
    )
  )

summary_all_assessed

#----------------------------------------------------------#
# save as xksx ----
#----------------------------------------------------------#

output_dir <- file.path(
  data_storage_path,
  "Datasets/species_list/rl_assessments"
)

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

write.csv(
  rl_comp,
  file.path(output_dir, "national_global_threat_comparison.csv"),
  row.names = FALSE
)
