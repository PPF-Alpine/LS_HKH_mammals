


# ➡️ this is PA, create the same for border regions
 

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

in_dir <- file.path(data_storage_path, "Datasets/species_list/rasterfiles")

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
# load border raster 
#---------------------------------------------#

border_raster<-terra::rast()

#---------------------------------------------#
# calculate species overlap with border regions
#---------------------------------------------#

# test first with few species 
border_overlap_test <- purrr::map_dfr(
  head(files_subset, 10),
  calculate_border_overlap,
  border_raster = border_raster
)

# run all 
border_overlap <- purrr::map_dfr(
  files_subset,
  calculate_border_overlap,
  border_raster = border_raster
)

writexl::write_xlsx(
  pa_overlap,
  file.path(data_storage_path, "Output/transboundary/species_border_overlap.xlsx")
)
