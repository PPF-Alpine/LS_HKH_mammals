library(sf)
library(terra)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(readxl)

source(here::here("R/00_Config_file.R"))
#---------------------------------------------#
# # load the individual raster files 
#---------------------------------------------#
out_dir <- file.path(
  data_storage_path,
  "Datasets",
  "human_footprint_GLCLU"
)

# List all tif files
files <- list.files(
  out_dir,
  pattern = "\\.tif$",
  full.names = TRUE
)

length(files)  

# Create a  raster
glclu <- vrt(files)

glclu
plot(glclu)

#---------------------------------------------#
# #crop and mask it 
#---------------------------------------------#
# 
template <- rast(file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif"))
plot(template)

glclu_crop <- crop(glclu, ext(template), snap = "out")
template_30m <- resample(template, glclu_crop, method = "near")
glclu_mask <- mask(glclu_crop, template_30)
#---------------------------------------------#
# save it 
#---------------------------------------------#