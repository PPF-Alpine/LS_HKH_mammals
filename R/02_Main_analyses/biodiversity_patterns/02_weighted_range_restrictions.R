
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
# weight range restrictions 
#---------------------------------------------#

# give a weight to elev range, range restriction, within hkh proptorion of species range 

species_weights <- species_list |>
  mutate(total_area_log = log1p(total_area_km2)) |>
  distinct(species, .keep_all = TRUE) |>
  select(
    species,
    total_area_km2,
    total_area_log,
    elevational_range,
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
      is.na(elevational_range) | elevational_range <= 0,
      NA,
      1 / elevational_range
    ),
    weight_hkh_endemism = ifelse(
      is.na(pct_in_HKH_area),
      NA,
      pct_in_HKH_area / 100
    )
  )


species_weights <- species_weights |>
  mutate(
    across(
      starts_with("weight_"),
      ~ {
        if (all(is.na(.x))) {
          .x
        } else {
          .x / max(.x, na.rm = TRUE)
        }}))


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
  raster_files,
  template,
  species_weights,
  weight_log_geo_range
)

geo_weighted <- calculate_weighted_index(
  raster_files,
  template,
  species_weights,
  weight_geo_range
)


elev_weighted <- calculate_weighted_index(
  raster_files,
  template,
  species_weights,
  weight_elev_range
)


hkh_weighted <- calculate_weighted_index(
  raster_files,
  template,
  species_weights,
  weight_hkh_endemism
)


#---------------------------------------------#
# save rasters 
#---------------------------------------------#
dir.create(
  file.path(data_storage_path, "Output/biodiv_dimensions"),
  recursive = TRUE,
  showWarnings = FALSE
)

writeRaster(elev_weighted,file.path(data_storage_path, "Output/biodiv_dimensions/elev_weighted.tif"), overwrite = TRUE)
writeRaster(geo_weighted,file.path(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"), overwrite = TRUE)
writeRaster(hkh_weighted,file.path(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"), overwrite = TRUE)
writeRaster(log_geo_weighted,file.path(data_storage_path, "Output/biodiv_dimensions/log_geo_weighted.tif"), overwrite = TRUE)



