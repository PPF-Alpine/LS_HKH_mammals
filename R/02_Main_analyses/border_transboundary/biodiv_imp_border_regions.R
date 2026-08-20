
library(terra)
library(sf)
library(dplyr)
library(tibble)

source(here::here("R/00_Config_file.R"))


#---------------------------------------------#
# biodiversity importance overall in border regions
#---------------------------------------------#
biodiv_imp <- rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_equal_weighted.tif")
)


#