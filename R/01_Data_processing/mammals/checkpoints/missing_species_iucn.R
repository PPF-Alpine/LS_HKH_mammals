library(dplyr)
library(readxl)

#----------------------------------------------------------#
#        get species list 
#----------------------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx")
)

#----------------------------------------------------------#
#       missing iucn
#----------------------------------------------------------#


iucn <- read.csv(
  file.path(
    data_storage_path,
    "Datasets/RL_assessments/global_assessment_HKH_mammals_missing_sp.csv"
  )
) |>
  rename(
    species = sciname,
    year_assessed_global = year_published,
    iucn_criteria_global = criteria,
    citation_iucn_global = citation,
    status_code_global = red_list_code,
    common_names_iucn = common_name,
    order = order_name,
    family = family_name,
    range_global = range
  ) |>
  mutate(across(everything(), as.character))

species_list_updated <- species_list |>
  left_join(
    iucn,
    by = "species",
    suffix = c("", "_new")
  ) |>
  mutate(
    across(ends_with("_new"), as.character),
    
    order = coalesce(order, order_new),
    family = coalesce(family, family_new),
    common_names_iucn = coalesce(common_names_iucn, common_names_iucn_new),
    status_code_global = coalesce(status_code_global, status_code_global_new),
    year_assessed_global = coalesce(year_assessed_global, year_assessed_global_new),
    iucn_criteria_global = coalesce(iucn_criteria_global, iucn_criteria_global_new),
    citation_iucn_global = coalesce(citation_iucn_global, citation_iucn_global_new),
    threats_code = coalesce(threats_code, threats_code_new),
    threats_description = coalesce(threats_description, threats_description_new),
    stresses_code = coalesce(stresses_code, stresses_code_new),
    stresses_description = coalesce(stresses_description, stresses_description_new),
    pop_trend_global = coalesce(pop_trend_global, pop_trend_global_new),
    range_global = coalesce(range_global, range_global_new),
    country_code_global = coalesce(country_code_global, country_code_global_new),
    habitats_iucn = coalesce(habitats_iucn, habitats_iucn_new)
  )|>
  select(-ends_with("_new"))|>
  select(-X,-red_list_version,
         -threats_summary,
         -ecosystem_description_iucn,
         -ecosystem_code_iucn,
         -conservation_action_code_iucn,
         -conservation_action_description_iucn)


#----------------------------------------------------------#
#       add status summary
#----------------------------------------------------------#

status_lookup <- tibble::tribble(
  ~status_code_global, ~status_summary_global_lookup,
  "CR", "threatened",
  "DD", "data deficient",
  "EN", "threatened",
  "LC", "not threatened",
  "NT", "threatened",
  "VU", "threatened"
)

species_list_updated <- species_list_updated |>
  left_join(status_lookup, by = "status_code_global") |>
  mutate(
    status_summary_global = coalesce(
      status_summary_global,
      status_summary_global_lookup
    )
  ) |>
  select(-status_summary_global_lookup)

#----------------------------------------------------------#
#       save update 
#----------------------------------------------------------#
writexl::write_xlsx(species_list_updated,
                    (paste0(data_storage_path,"Datasets/species_list/HKH_mammal_list/species_list_updated.xlsx")))



