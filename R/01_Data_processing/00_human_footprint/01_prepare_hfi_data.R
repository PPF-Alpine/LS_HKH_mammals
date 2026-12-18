#----------------------------------------------------------#
# 1. Set up  -----
#----------------------------------------------------------#

# Load configuration file
source(here::here("R/00_Config_file.R"))


# Load required libraries
library(terra)
library(sf)
library(dplyr)
library(ggplot2)
library(elevatr)

#----------------------------------------------------------#
# Load human footprint index (HFI) and land use change info --
#----------------------------------------------------------#
hfi <- rast(file.path(data_storage_path, "Datasets/human_footprint/HFI/hii_2020-01-01.tif"))

## https://wcshumanfootprint.org/data-access 


# source HKH boundary
hkh_boundary <- sf::st_read(file.path(data_storage_path, "Datasets/HKH_boundary/HKH_Boundary.shp"))

#----------------------------------------------------------#
# crop and mask HFI and LUC to hkh  -
#----------------------------------------------------------#

#  raster CRS
hkh <- project(vect(hkh_boundary), crs(hfi))

hfi_cropped <- crop(hfi, hkh)

# 1 inside HKH, NA outside
inside_hkh <- rasterize(
  hkh,
  hfi_cropped,
  field = 1,
  background = NA,
  touches = TRUE
)

hfi_hkh <- mask(hfi_cropped, inside_hkh)

#  missing cells inside HKH fill with 0
hfi_hkh <- ifel(
  !is.na(inside_hkh) & is.na(hfi_hkh),
  0,
  hfi_hkh
)

plot(hfi_hkh)

 
# resample to 1km resolution 
# HKH grid (30 arc-seconds); the same grid as the composite index, which
#   is made later from these layers
template <- rast(
  file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif")
)

# resample to biodiv importanct
hfi_hkh_crop <- crop(hfi_hkh, template)
hfi_hkh_rs <- resample(hfi_hkh_crop, template, method = "bilinear")



# divide by 100 (wcs multiplies by 100)

hfi_hkh_rs <- hfi_hkh_rs / 100
hfi_hkh <- hfi_hkh / 100

# explanation values cells !!
#-----------------------------------------------------------#
# create tertiles high, medium, low biodiversity hfi 
#------------------------------------------------------------#

# skewed (depending on the distribution)? transformation to even the data distribution before splitting into tertiles ?
# not needed
# reasoning 

# check tertiles 
quantile(
  terra::values(hfi_hkh_rs),
  probs = c(0, 1/3, 2/3, 1),
  na.rm = TRUE
)

hfi_hkh_rs_class  <- classify_raster_3(hfi_hkh_rs)

plot(hfi_hkh_rs_class)


#----------------------------------------------------------#
# save results as tif 
#----------------------------------------------------------#

writeRaster(
  hfi_hkh,
  file.path(data_storage_path, "Datasets/hfi/hfi_hkh.tif"),
  overwrite = TRUE
)

writeRaster(
  hfi_hkh_rs,
  file.path(data_storage_path, "Datasets/hfi/hfi_hkh_resample.tif"),
  overwrite = TRUE
)

writeRaster(
  hfi_hkh_rs_class,
  file.path(data_storage_path, "Datasets/hfi/hfi_hkh_tertiles.tif"),
  overwrite = TRUE
)

