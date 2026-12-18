# Load configuration file (packages, functions, data_storage_path)
source(here::here("R/00_Config_file.R"))


#---------------------------------------------#
# save 
#---------------------------------------------#

writexl::write_xlsx(
  matches_select,
  file.path(data_storage_path, "Datasets/species_list/species_metadata/species_list_HKH_mammals_TAXONOMIES.xlsx"))



taxonomies <- readxl::read_xlsx(file.path(data_storage_path, "Datasets/species_list/species_metadata/species_list_HKH_mammals_TAXONOMIES.xlsx"))


library(dplyr)

table_taxonomy <- taxonomies |>
  group_by(mdd_order, mdd_family) |>
  summarise(
    species_in_family = n_distinct(orig_checklist_name, na.rm = TRUE),
    .groups = "drop"
  ) |>
  left_join(
    taxonomies |>
      group_by(mdd_order) |>
      summarise(
        species_in_order = n_distinct(orig_checklist_name, na.rm = TRUE),
        .groups = "drop"
      ),
    by = "mdd_order"
  ) |>
  arrange(desc(species_in_order), mdd_order,
          desc(species_in_family), mdd_family) |>
  select(
    Order = mdd_order,
    `Species in order` = species_in_order,
    Family = mdd_family,
    `Species in family` = species_in_family
  )

knitr::kable(table_taxonomy)
