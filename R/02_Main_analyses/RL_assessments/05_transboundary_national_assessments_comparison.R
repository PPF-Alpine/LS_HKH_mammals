
#--------------------------------------------------------------------------------------------------------------#
# how many of the transboundary species are assessed by only one country, both or how do the assessments differ
#---------------------------------------------------------------------------------------------------------------#

# check out e.g.,  different assessments across different countries

# load transboundary species df 

species_list_ass <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_updated.xlsx"),na=c("NA")
) |> select(species,status_summary_national,status_code_national,countries_iso,status_summary_global)|>
  mutate(
    countries_iso = if_else(
      str_squish(countries_iso) ==
        "Nepal, India, Pakistan, Myanmar, Viet Nam, Thailand, Indonesia, Philippines (the), Singapore",
      "South Asian CAMP, no ref to country",
      countries_iso
    )
  ) 


species_list_transb <- readxl::read_excel(
  file.path(data_storage_path, "Output/transboundary/border_species/transboundary_species_segments.xlsx")
) |>
  filter(transboundary == "yes")|>
  distinct(species,pair_id,country_a,country_b)


#---------------------------------------------#
# join assessments by country
#---------------------------------------------#
assessment_lookup <- species_list_ass |>
  distinct()

border_species_assessments <- species_list_transb |>
  left_join(
    assessment_lookup,
    by = c("species", "country_a" = "countries_iso")
  ) |>
  rename(
    status_summary_global_a = status_summary_global,
    status_summary_national_a = status_summary_national,
    status_a = status_code_national
  ) |>
  left_join(
    assessment_lookup,
    by = c("species", "country_b" = "countries_iso")
  ) |>
  rename(
    status_summary_global_b = status_summary_global,
    status_summary_national_b = status_summary_national,
    status_b = status_code_national
  )|>
  distinct()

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


