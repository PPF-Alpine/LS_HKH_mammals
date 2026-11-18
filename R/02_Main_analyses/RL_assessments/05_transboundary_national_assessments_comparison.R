
#--------------------------------------------------------------------------------------------------------------#
# how many of the transboundary species are assessed by only one country, both or how do the assessments differ
#---------------------------------------------------------------------------------------------------------------#

# 🔁🔁🔁🔁🔁🔁 check disagreeing asseessments for same country

# load transboundary species df 

species_list_ass <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list",
    "species_list_HKH_mammals_ANALYSES.xlsx"
  ),na=c("NA")) |> 
  select(species,status_summary_national,status_code_national,country_nat_ass,status_summary_global,transboundary,country_pairs)



#---------------------------------------------#
# join assessments by country
#---------------------------------------------#
library(dplyr)
library(tidyr)
library(stringr)

# One row per species and border pair
species_list_transb <- species_list_ass |>
  filter(transboundary == TRUE, !is.na(country_pairs)) |>
  distinct(species, country_pairs) |>
  separate_longer_delim(country_pairs, delim = ";") |>
  mutate(country_pairs = str_trim(country_pairs)) |>
  filter(country_pairs != "") |>
  separate_wider_delim(
    country_pairs,
    delim = "-",
    names = c("country_a", "country_b")
  ) |>
  mutate(across(c(country_a, country_b), str_trim)) |>
  distinct(species, country_a, country_b)

# One assessment per species and country
assessment_lookup <- species_list_ass |>
  transmute(
    species,
    country = str_trim(country_nat_ass),
    status_summary_global,
    status_summary_national,
    status = str_trim(status_code_national)
  ) |>
  filter(!is.na(country), country != "", !is.na(status), status != "") |>
  distinct()

# Attach assessments to each side of the border
border_species_assessments <- species_list_transb |>
  left_join(
    assessment_lookup |>
      rename(
        status_summary_global_a = status_summary_global,
        status_summary_national_a = status_summary_national,
        status_a = status
      ),
    by = c("species", "country_a" = "country"),
    relationship = "many-to-one"
  ) |>
  left_join(
    assessment_lookup |>
      rename(
        status_summary_global_b = status_summary_global,
        status_summary_national_b = status_summary_national,
        status_b = status
      ),
    by = c("species", "country_b" = "country"),
    relationship = "many-to-one"
  )


assessment_lookup |>
  add_count(species, country, name = "n_records") |>
  filter(n_records > 1) |>
  arrange(species, country, status)
#---------------------------------------------#
# differences in assessments per country
#---------------------------------------------#

assessment_lookup|>
  distinct(status_code_national)

scores <- c(
  LC = 0,
  NT = 1,
  VU = 2,
  EN = 3,
  CR = 4,
  RE = 5,
  DD = 6
)

border_species_assessments <- border_species_assessments |>
  mutate(
    score_a = scores[status_a],
    score_b = scores[status_b],
    score_difference = abs(score_a - score_b),
    assessment_case = case_when(
      !is.na(score_a) & !is.na(score_b) & score_a == score_b ~ "Same category",
      !is.na(score_a) & !is.na(score_b) & score_a != score_b ~ "Different category",
      !is.na(score_a) &  is.na(score_b) ~ "country A assessed",
      is.na(score_a) & !is.na(score_b) ~ "country B assessed",
      TRUE ~ "Neither assessed"
    )
  )

#---------------------------------------------#
# overview assessments
#---------------------------------------------#
assessment_case_summary <- border_species_assessments |>
  mutate(
    assessment_case = factor(
      assessment_case,
      levels = c(
        "Same category",
        "Different category",
        "country A assessed",
        "country B assessed",
        "Neither assessed"
      )
    )
  ) |>
  count(assessment_case, name = "n") |>
  mutate(prop = n / sum(n))

assessment_case_summary

species_countrypairs <- border_species_assessments |>
  count(species, name = "n_country_pairs")

species_countrypairs|>
  count(n_country_pairs>1)
116/286

#---------------------------------------------#
# write to xlsx 
#---------------------------------------------#

writexl::write_xlsx(border_species_assessments,
                    (paste0(data_storage_path,"Output/transboundary/border_species/transboundary_species_RL_assessments.xlsx")))


