
#---------------------------------------------#
# weight range restrictions 
#---------------------------------------------#

#librarys
# config file
# pkgs
library(terra)
library(tidyterra)
library(ggplot2)
library(patchwork)
library(sf)
library(dplyr)
library(grid)

source(here::here("R/00_Config_file.R"))
#---------------------------------------------#
# get species raster files
#---------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_updated.xlsx")
)|>
  mutate(total_area_log = log1p(total_area_km2))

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
# weight range restrictions 
#---------------------------------------------#

# give a weight to elev range, range restriction, hkh percentage 

species_weights <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_updated.xlsx")
) |>
  mutate(total_area_log = log1p(total_area_km2)) |>
  distinct(species, .keep_all = TRUE) |>
  select(
    species,
    total_area_km2,
    total_area_log,
    elev_range,
    pct_in_HKH_area
  ) |>
  mutate(
    weight_log_geo_range = ifelse(
      is.na(total_area_log) | total_area_log <= 0,
      NA,
      1 / total_area_log
    ),
    weight_geo_range = ifelse(
      is.na(total_area_km2) | total_area_km2 <= 0,
      NA,
      1 / total_area_km2
    ),
    weight_elev_range = ifelse(
      is.na(elev_range) | elev_range <= 0,
      NA,
      1 / elev_range
    ),
    weight_hkh_endemism = ifelse(
      is.na(pct_in_HKH_area),
      NA,
      pct_in_HKH_area / 100
    )
  )

species_weights |>
  count(species) |>
  filter(n > 1)
#---------------------------------------------#
# load template 
#---------------------------------------------#

template <- rast(
  file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif")
)

#---------------------------------------------#
# calculate species weighted richness 
#---------------------------------------------#
log_geo_weighted <- calculate_weighted_index(
  files_subset,
  template,
  species_weights,
  weight_log_geo_range
)

geo_weighted <- calculate_weighted_index(
  files_subset,
  template,
  species_weights,
  weight_geo_range
)


elev_weighted <- calculate_weighted_index(
  files_subset,
  template,
  species_weights,
  weight_elev_range
)

plot(elev_weighted)


hkh_weighted <- calculate_weighted_index(
  files_subset,
  template,
  species_weights,
  weight_hkh_endemism
)


plot(log_geo_weighted)
plot(geo_weighted)
#---------------------------------------------#
# save rasters 
#---------------------------------------------#
writeRaster(elev_weighted,file.path(data_storage_path, "Output/biodiv_dimensions/elev_weighted.tif"))
writeRaster(geo_weighted,file.path(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"))
writeRaster(hkh_weighted,file.path(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"))
writeRaster(log_geo_weighted,file.path(data_storage_path, "Output/biodiv_dimensions/log_geo_weighted.tif"))



plot(geo_weighted_scaled)
