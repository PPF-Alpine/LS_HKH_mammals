
library(terra)
library(sf)
library(stringr)
library(purrr)
library(dplyr)
library(tibble)


source(here::here("R/00_Config_file.R"))


# load dem
# global GMTED2010 DEM (30 arc-seconds); copy it into Datasets/DEM_global/
dem <- terra::rast(file.path(data_storage_path, "Datasets/DEM_global/GMTED2010_30.tiff"))

# species list
species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx")) |>
  rename(sciname = species)


# mammals gpkg
mammals_multi <- sf::st_read(file.path(
    data_storage_path,
    "Datasets/species_list/MDD_downloads/mammals_raw.gpkg"))

#----------------------------------------------------------#
# ♻ FOR ALL SPECIES -----
#------------------------------------------------

# check if any empty geometries
species_empty_geometry <- mammals_multi |>
  filter(sf::st_is_empty(geom)) |>
  sf::st_drop_geometry() |>
  distinct(sciname)

mammals_multi <- mammals_multi |>
  filter(!sf::st_is_empty(geom)) |>
  sf::st_transform(crs = terra::crs(dem))

# 
species_not_in_mammals_multi <- species_list |>
  distinct(sciname) |>
  filter(!sciname %in% mammals_multi$sciname)

species_not_in_mammals_multi

species_to_process <- species_list |>
  filter(sciname %in% mammals_multi$sciname)

# Run elevational refinement
# uses min and max elev ranges to mask distribution range 

res <- run_all_species(mammals_multi,
  species_to_process,
  dem,
  data_storage_path)

res$out_dir
res$errors




