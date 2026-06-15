

library(sf)
library(terra)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(readxl)

source(here::here("R/00_Config_file.R"))

#---------------------------------------------#
# get species raster files
#---------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/full_species_LS.xlsx")
)

target_species <- unique(species_list$species)
target_keys <- str_replace_all(target_species, " ", "_")

in_dir <- file.path(data_storage_path, "Datasets", "species_list", "rasterfiles")

files <- list.files(
  in_dir,
  pattern = "_elev_masked\\.tif$",
  full.names = TRUE
)

file_species_keys <- tools::file_path_sans_ext(basename(files)) |>
  str_remove("_elev_masked$")

files_subset <- files[file_species_keys %in% target_keys]

message("Found ", length(files_subset), " rasters for target species.")

#---------------------------------------------#
# load pa raster 
#---------------------------------------------#

pa_raster<-terra::rast("C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/PA_HKH_complete_clean.tiff")

#---------------------------------------------#
# calculate species overlap with protected areas
#---------------------------------------------#

# test first with few species 
pa_overlap_test <- purrr::map_dfr(
  head(files_subset, 10),
  calculate_pa_overlap,
  pa_raster = pa_raster
)

# run all 
pa_overlap <- purrr::map_dfr(
  files_subset,
  calculate_pa_overlap,
  pa_raster = pa_raster
)

writexl::write_xlsx(
  pa_overlap,
  file.path(data_storage_path, "Output/pa/species_protected_area_overlap.xlsx")
)
