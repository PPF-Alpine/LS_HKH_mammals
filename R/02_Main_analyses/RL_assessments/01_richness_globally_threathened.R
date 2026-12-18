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
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_ANALYSES.xlsx")
) |>
  filter(status_summary_global=="threatened")

unique(species_list$status_code_national)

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
# calculate total species richness within HKH
#---------------------------------------------#
template <- rast(file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif"))


species_richness_hkh <- calculate_species_richness(
  files_subset = files_subset,
  template = template
)

plot(species_richness_hkh)

#---------------------------------------------#
# save richness file 
#---------------------------------------------#

dir.create(
  file.path(data_storage_path, "Output/biodiv_dimensions"),
  recursive = TRUE,
  showWarnings = FALSE
)

writeRaster(species_richness_hkh,file.path(data_storage_path, "Output/biodiv_dimensions/global_threathened_species_richness.tif"), overwrite = TRUE)

global(species_richness_hkh, "max", na.rm = TRUE)
global(species_richness_hkh, "mean", na.rm = TRUE)
freq(species_richness_hkh)
