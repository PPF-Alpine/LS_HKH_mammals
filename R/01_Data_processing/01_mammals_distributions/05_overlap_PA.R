

library(sf)
library(terra)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(readxl)

source(here::here("R/00_Config_file.R"))

# HKH grid (30 arc-seconds); the protected-area raster is made on it
template <- terra::rast(
  file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif")
)

#---------------------------------------------#
# get species raster files
#---------------------------------------------#

species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx")) |>
  rename(sciname = species)

files <- list.files(
  file.path(data_storage_path, "Datasets/species_list/rasterfiles"),
  pattern = "\\.tif$",
  full.names = TRUE)

raster_files <- tibble(
  file = files,
  sciname = basename(files) |>
    tools::file_path_sans_ext() |>
    str_extract("^[^_]+_[^_]+") |>
    str_replace_all("_", " ")) |>
  filter(sciname %in% species_list$sciname) |>
  distinct(sciname, .keep_all = TRUE)

#---------------------------------------------#
# load pa raster 
#---------------------------------------------#

pa_shp <- sf::st_read(
  file.path(data_storage_path,
    "Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL_clean.shp")) |>
  sf::st_transform(crs = terra::crs(template)) |> sf::st_make_valid()

pa_shp$protected <- 1L

pa_raster <- terra::rasterize(
  terra::vect(pa_shp),
  template,
  field = "protected",
  background = 0,
  touches = TRUE
)

pa_raster <- terra::mask(pa_raster, template)

# Check that both 0 and 1 are present
terra::freq(pa_raster)

plot(pa_raster)


#---------------------------------------------#
# calculate species overlap with protected areas
#---------------------------------------------#

# test first with few species 
pa_overlap_test <- purrr::map_dfr(
  head(files, 10),
  calculate_pa_overlap,
  pa_raster = pa_raster
)

# run all species
pa_overlap <- purrr::map_dfr(
  files,
  calculate_pa_overlap,
  pa_raster = pa_raster)


length(unique(pa_overlap$species))

pa_overlap_subset <- pa_overlap|>
  filter(species %in% species_list$sciname) |>
  distinct(species, .keep_all = TRUE)


#---------------------------------------------#
# save to species metadata folder
#---------------------------------------------#

writexl::write_xlsx(
  pa_overlap_subset,
  file.path(data_storage_path, "Datasets/species_list/species_metadata/species_protected_area_overlap.xlsx"))

# also save the PA raster 
terra::writeRaster(pa_raster,file.path(
  data_storage_path,
  "Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL_clean.tiff"),
  overwrite = TRUE)
