

# join datasets in metadata to species list 

library(terra)
library(dplyr)
library(stringr)
library(tibble)

source(here::here("R/00_Config_file.R"))

#---------------------------------------------#
# load species list 
#---------------------------------------------#

#species_list <- readxl::read_excel(
#  file.path(data_storage_path,
#   "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx"))

species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx")) |>
  select(-pct_in_HKH_cells,-total_area_km2,-hkh_area_km2,-pct_in_HKH_area,-protected_overlap_pct,-border,-transboundary)

#---------------------------------------------#
# metadata files 
#---------------------------------------------#

# protected areas
species_pa <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/species_metadata/species_protected_area_overlap.xlsx")) 


# area size
species_area <- readr::read_csv(file.path(
  data_storage_path,
  "Datasets/species_list/species_metadata/hkh_mammals_area.csv"))


# border area overlap 
species_border_overview <- readr::read_csv(file.path(data_storage_path,
  "Datasets/species_list/species_metadata/species_border_overview.csv"))


# tranboundary yes 
species_transb <- readr::read_csv(file.path(data_storage_path,
  "Datasets/species_list/species_metadata/transboundary_true.csv"))


#---------------------------------------------#
# join datasets together
#---------------------------------------------#

# pa df: protected cells ; protected_overlap_pct 

# species area: all columns 

# species border overview: all columns 

# tranboundary: all columns 

# joinby species 

# Keep required PA columns
species_pa <- species_pa |>
  select(species, protected_cells, protected_overlap_pct) |>
  distinct()

# Remove identical duplicate metadata rows
species_area <- species_area |> distinct()
species_border_overview <- species_border_overview |> distinct()
species_transb <- species_transb |> distinct()

species_list_joined <- species_list |> left_join(species_pa,
    by = "species",
    relationship = "many-to-one"
  ) |>
  left_join(
    species_area,
    by = "species",
    relationship = "many-to-one"
  ) |>
  left_join(
    species_border_overview,
    by = "species",
    relationship = "many-to-one") |>
  left_join(species_transb,
    by = "species",
    relationship = "many-to-one") |>
  mutate(transboundary = coalesce(transboundary, FALSE))

stopifnot(nrow(species_list_joined) == nrow(species_list))

#---------------------------------------------#
# save 
#---------------------------------------------#


writexl::write_xlsx(
  species_list_joined,
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_ANALYSES.xlsx")
)


