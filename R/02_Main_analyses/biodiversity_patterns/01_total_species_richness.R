library(sf)
library(terra)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(readxl)

source(here::here("R/00_Config_file.R"))

#---------------------------------------------#
# species list 
#---------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_ANALYSES.xlsx")
)

#---------------------------------------------#
# read raster files 
#---------------------------------------------#

files <- list.files(
  file.path(data_storage_path, "Datasets/species_list/rasterfiles"),
  pattern = "\\.tif$",
  full.names = TRUE,
  ignore.case = TRUE
)

raster_files <- tibble(
  file = files,
  sciname = basename(files) |>
    tools::file_path_sans_ext() |>
    str_extract("^[^_]+_[^_]+") |>
    str_replace_all("_", " ")
) |>
  filter(sciname %in% species_list$species) |>
  distinct(sciname, .keep_all = TRUE)



#---------------------------------------------#
# calculate total species richness within HKH
#---------------------------------------------#
template <- rast(file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif"))


species_richness_hkh <- calculate_species_richness(
  files_subset = raster_files$file,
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

writeRaster(species_richness_hkh,file.path(data_storage_path, "Output/biodiv_dimensions/total_species_richness.tif"), overwrite = TRUE)

global(species_richness_hkh, "max", na.rm = TRUE)
global(species_richness_hkh, "mean", na.rm = TRUE)
freq(species_richness_hkh)

