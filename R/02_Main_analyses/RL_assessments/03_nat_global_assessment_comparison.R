
# Load configuration file
source(here::here("R/00_Config_file.R"))

#----------------------------------------------------------#
# load red list assesments -----
#----------------------------------------------------------#

library(tidyverse)
library(ggplot2)
library(patchwork)
library(scales)

# load RL and HKH list

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_updated.xlsx")
) |>
  mutate(
    countries_iso = if_else(
      str_squish(countries_iso) ==
        "Nepal, India, Pakistan, Myanmar, Viet Nam, Thailand, Indonesia, Philippines (the), Singapore",
      "South Asian CAMP, no ref to country",
      countries_iso
    )
  ) |>
  select(
    species,
    status_code_national, countries_iso,
    status_summary_national, year_assessed_national,
    year_assessed_global, status_code_global, status_summary_global
  ) |>
  mutate(across(everything(), ~ na_if(.x, "NA")))



species_list <- read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx"
  )
)


#----------------------------------------------------------#
# how many are listed globally and nationally--
#----------------------------------------------------------#
# global 
species_list|>
  distinct(species)|>
  nrow()

species_list|>
  filter(is.na(status_summary_global))|>
  distinct(species)|>
  nrow()

species_list|>
  filter(status_summary_global=="data deficient")|>
  distinct(species)|>
  nrow()

species_list|>
  filter(status_summary_global=="threatened")|>
  distinct(species)|>
  nrow()

species_list|>
  filter(status_summary_global=="not threatened")|>
  distinct(species)|>
  nrow()

species_list |>
  distinct(species, status_summary_global) |>
  count(species, name = "n_statuses") |>
  filter(n_statuses > 1)

#national 
species_list|>
  filter(status_summary_national=="threatened")|>
  distinct(species)|>
  nrow()

species_list|>
  filter(status_summary_national=="not threatened")|>
  distinct(species)|>
  nrow()

species_list|>
  filter(status_summary_national=="data deficient")|>
  distinct(species)|>
  nrow()

species_list|>
  filter(is.na(status_summary_national))|>
  distinct(species)|>
  nrow()

species_list |>
  group_by(species) |>
  summarise(
    assessed_nationally = any(!is.na(status_summary_national)),
    .groups = "drop"
  ) |>
  filter(!assessed_nationally) |>
  nrow()
#----------------------------------------------------------#
# add national global assessment -----
#----------------------------------------------------------#

rl_full <- species_list |>
  mutate(
    global_assessed   = !is.na(status_code_global),
    national_assessed = !is.na(status_code_national),
    
    global_dd   = status_code_global == "DD",
    national_dd = status_code_national == "DD",
    
    assessment_status = case_when(
      is.na(status_code_global) & is.na(status_code_national) ~ "Not assessed",
      global_dd | national_dd ~ "Data deficient",
      global_assessed & national_assessed ~ "Global + National",
      global_assessed & !national_assessed ~ "Global only",
      !global_assessed & national_assessed ~ "National only"
    )
  )

rl_full_species <- rl_full |>
  group_by(species) |>
  summarise(
    global_assessed   = any(global_assessed),
    national_assessed = any(national_assessed),
    global_dd         = any(global_dd, na.rm = TRUE),
    national_dd       = any(national_dd, na.rm = TRUE),
    
    assessment_status = case_when(
      !global_assessed & !national_assessed ~ "Not assessed",
      global_dd | national_dd ~ "Data deficient",
      global_assessed & national_assessed ~ "Global + National",
      global_assessed & !national_assessed ~ "Global only",
      !global_assessed & national_assessed ~ "National only"
    ),
    .groups = "drop"
  )

table(rl_full_species$assessment_status)
prop.table(table(rl_full_species$assessment_status))

#----------------------------------------------------------#
# upgraded or downgraded ? -----
#----------------------------------------------------------#
# rl_comp <- rl_full |> filter(assessment_status== "Global + National")

rl_comp <- rl_full |>
  filter(assessment_status %in% c("Global + National",
                                  "Data deficient"))

rl_levels <- c("LC"=1, "NT"=2, "VU"=3, "EN"=4, "CR"=5,"RE"=6)

rl_comp <- rl_comp |>
  mutate(
    rl_global_num   = rl_levels[status_code_global],
    rl_national_num = rl_levels[status_code_national]
  )


rl_comp <- rl_comp |>
  mutate(
    rl_change = case_when(
      
      # DD cases (explicit, non-ordinal)
      status_code_national == "DD" & status_code_global != "DD" ~ 
        "Data deficient nationally",
      
      status_code_global == "DD" & status_code_national != "DD" ~ 
        "Data deficient globally",
      
      status_code_global == "DD" & status_code_national == "DD" ~ 
        "Data deficient both",
      
      # Ordinal comparisons (only LC–CR on both sides)
      !is.na(rl_global_num) & !is.na(rl_national_num) & 
        rl_national_num > rl_global_num ~ 
        "Upgraded nationally",
      
      !is.na(rl_global_num) & !is.na(rl_national_num) & 
        rl_national_num < rl_global_num ~ 
        "Downgraded nationally",
      
      !is.na(rl_global_num) & !is.na(rl_national_num) & 
        rl_national_num == rl_global_num ~ 
        "Same category",
      
      # Catch remaining cases (e.g. NA assessments)
      TRUE ~ "Not comparable / not assessed"
    )
  )

test <- rl_comp |> filter(species=="Ailurus fulgens")

rl_comp |>
  filter(
    rl_change %in% c( "Data deficient nationally",
                      "Data deficient globally",
                      "Data deficient both",
      "Upgraded nationally",
      "Downgraded nationally",
      "Same category"
    )
  ) |>
  count(rl_change) |>
  mutate(
    prop = n / sum(n)
  )

#----------------------------------------------------------#
#   comparison among national assessemnts
#----------------------------------------------------------#


library(dplyr)
library(stringr)

national_assessments <- species_list |>
  mutate(
    status_code_national = str_to_upper(
      str_trim(as.character(status_code_national))
    ),
    country_nat_ass = str_trim(
      as.character(country_nat_ass)
    ),
    status_code_national = na_if(status_code_national, ""),
    status_code_national = replace(
      status_code_national,
      status_code_national %in% c("NA", "N/A", "NULL"),
      NA_character_
    )
  ) |>
  filter(
    !is.na(status_code_national),
    !is.na(country_nat_ass),
    country_nat_ass != ""
  ) |>
  distinct(
    species,
    country_nat_ass,
    status_code_national,
    .keep_all = TRUE
  )


species_category_comparison <- national_assessments |>
  group_by(species, order, family) |>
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


species_different_categories <- species_category_comparison |>
  filter(
    n_countries_assessed >= 2,
    differently_assessed
  ) |>
  arrange(desc(n_categories), species)

species_different_categories

comparison_summary <- species_category_comparison |>
  filter(n_countries_assessed >= 2) |>
  summarise(
    n_species_compared = n(),
    n_differently_assessed = sum(differently_assessed),
    pct_differently_assessed =
      100 * n_differently_assessed / n_species_compared
  )

comparison_summary

summary_all_assessed <- species_category_comparison |>
  summarise(
    n_species_with_assessment = n(),
    n_differently_assessed = sum(differently_assessed),
    pct_of_all_assessed =
      100 * n_differently_assessed /
      n_species_with_assessment
  )

summary_all_assessed


#----------------------------------------------------------#
#   save
#----------------------------------------------------------#

write.csv(rl_comp,paste0(data_storage_path,"Datasets/species_list/rl_assessments/national_global_threat_comparison.csv"))



