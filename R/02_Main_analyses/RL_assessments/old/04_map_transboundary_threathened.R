library(sf)
library(terra)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(readxl)

source(here::here("R/00_Config_file.R"))

#---------------------------------------------#
# get species lists
#---------------------------------------------#

species_list_ass <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_updated.xlsx")
) |>
  filter(status_summary_national=="threatened") # or national

# get list of transboundary species 
species_list <- readxl::read_excel(
  file.path(data_storage_path, "Output/transboundary/border_species/transboundary_species_segments.xlsx")
)|>
  filter(transboundary == "yes")|>
  filter(species %in% species_list_ass$species)
  

#---------------------------------------------#
# get species raster files
#---------------------------------------------#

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
# full transb species richness
#writeRaster(species_richness_hkh,file.path(data_storage_path, "Output/biodiv_dimensions/transb_species_richness.tif"))

# transb threathened richenss
writeRaster(species_richness_hkh,file.path(data_storage_path, "Output/biodiv_dimensions/transb_nat_threat_species_richness.tif"))

global(species_richness_hkh, "max", na.rm = TRUE)
global(species_richness_hkh, "mean", na.rm = TRUE)
freq(species_richness_hkh)
