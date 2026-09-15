

source(here::here("R/00_Config_file.R"))


# load files 
species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_updated.xlsx")
)


species_list_clean <- species_list |>
  mutate(
    order = order |>
      str_squish() |>
      str_to_lower() |>
      str_to_sentence(),
    
    family = family |>
      str_squish() |>
      str_to_lower() |>
      str_to_sentence()
  )
library(dplyr)
library(openxlsx)

# One record per species and taxonomic classification
taxonomy_unique <- species_list_clean |>
  distinct(species, order, family) |>
  filter(
    !is.na(order),
    !is.na(family)
  )

# Species richness per order
order_richness <- taxonomy_unique |>
  distinct(species, order) |>
  count(order, name = "n_species_order")

# Species richness per family
family_richness <- taxonomy_unique |>
  distinct(species, order, family) |>
  count(order, family, name = "n_species_family")

# Combine into one supplementary table
supp_table_taxonomy <- family_richness |>
  left_join(order_richness, by = "order") |>
  arrange(
    desc(n_species_order),
    order,
    desc(n_species_family),
    family
  ) |>
  select(
    Order = order,
    `Species per order` = n_species_order,
    Family = family,
    `Species per family` = n_species_family
  )

supp_table_taxonomy


openxlsx::write.xlsx(
  supp_table_taxonomy,
  file = file.path(
    data_storage_path,
    "MS_FIG_TABL/Tables/Table_SX_mammal_taxonomic_richness.xlsx"
  ),
  overwrite = TRUE
)
