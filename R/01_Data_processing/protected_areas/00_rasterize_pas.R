
library(terra)
library(sf)
library(sf)
library(dplyr)
library(units)

# Load configuration file
source(here::here("R/00_Config_file_HKH.R"))

#----------------------------------------------------------#
# load files  -----
#----------------------------------------------------------#


pa <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_pas_wdpa_clean.shp"
) |>
  st_make_valid()

pa <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_clip.shp"
) |>
  st_make_valid()

#----------------------------------------------------------#
# set template -----
#----------------------------------------------------------#

dem_crop <- rast(file.path(data_storage_path, "Datasets", "DEM_HKH", "DEM_HKH.tif"))
template <- dem_crop
plot(template)

# match CRS
pa <- st_transform(pa, crs(template))

# add raster value
pa$PA <- 1

# convert sf to terra vector
pa_vect <- terra::vect(pa)

# 
pa_raster <- template

# outside HKH  NA
pa_raster[] <- ifelse(!is.na(values(template)), 0, NA)

#----------------------------------------------------------#
# rasterize --
#----------------------------------------------------------#


# rasterize PA polygons 
pa_raster <- terra::rasterize(
  pa_vect,
  pa_raster,
  field = "PA",
  update = TRUE,
  touches = FALSE # true slightly overestimates, false underestimates protection
)

plot(pa_raster)

#----------------------------------------------------------#
# save raster  --
#----------------------------------------------------------#

writeRaster(pa_raster, "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/ALL_HKH_pas_wdpa_clean.tiff",overwrite=TRUE
) 
