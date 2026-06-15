library(sf)
library(terra)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(ggplot2)
library(units)
library(lwgeom)

# get the full border length natural earth/ GADM and cut in 100km long pieces --> check out github code 



#---------------------------------------------#
# cut by HKH boundary
#---------------------------------------------#

border <- sf::st_read(paste0(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp"))
species_richness_total<-rast(paste0(data_storage_path, "Datasets/species_list/species_richness/HKH_species_richness_TOTAL.tif"))

# raster CRS
border <- st_transform(border, terra::crs(species_richness_total))

# create study-area polygon 
study_area <- species_richness_total
study_area[!is.na(study_area)] <- 1

study_area_poly <- terra::as.polygons(
  study_area,
  dissolve = TRUE,
  na.rm = TRUE
)

study_area_sf <- st_as_sf(study_area_poly) |>
  st_make_valid()

study_area_sf_buf <- st_buffer(study_area_sf, dist = 50000)

# clip borders
borders_hkh_sf <- st_intersection(
  st_make_valid(border),
  study_area_sf_buf
)
plot(st_geometry(borders_hkh_sf))

sf::st_write(
  borders_hkh_sf,
  paste0(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs_HKH.gpkg"),
  delete_layer = TRUE
)
