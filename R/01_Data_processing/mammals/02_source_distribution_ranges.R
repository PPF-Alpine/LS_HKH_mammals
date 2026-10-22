
#----------------------------------------------------------#
# 0. Set up  -----
#----------------------------------------------------------#
library(here)
#devtools::install_github("alrobles/mdd")
library(mdd)
library(terra) # for plot
library(purrr)
library(tidyverse)
library(sf)

# Load configuration file
source(here::here("R/00_Config_file_HKH.R"))

#----------------------------------------------------------#
# 0. load files  -----
#----------------------------------------------------------#

# load files 
# dem 
# lc 
# species list 
# ecoregions


species_list <- readxl::read_excel(paste0(data_storage_path,"Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx"))|>
  rename(sciname=species)

# for missing species without raster (compare and check lists script)
#species_list <- species_without_raster|>
 # rename(sciname=species)

#----------------------------------------------------------#
# Download mammal range from MDD  -----
#----------------------------------------------------------#
# for individual species 
# test
target_sciname <- "Ursus arctos"
mammal <- get_mdd_map(target_sciname)

x11()
plot(mammal)

all_sciname <- unique(species_list$sciname)

# save here: output_folder <- file.path(data_storage_path, "Datasets/species_list/MDD_downloads")

#----------------------------------------------------------#
# 🔁 run for all mammals download and safe to folder-----
#----------------------------------------------------------#
output_folder <- file.path(data_storage_path, "Datasets/species_list/MDD_downloads")
# dir.create(output_folder, recursive = TRUE, showWarnings = FALSE)

error_log <- tibble(sciname = character(), error_msg = character())

# Download and save each species separately
for (sci in all_sciname) {
  
  output_file <- file.path(
    output_folder,
    paste0(gsub(" ", "_", sci), ".rds")
  )
  
  if (file.exists(output_file)) next
  
  x <- fetch_one(sci)
  
  if (!is.null(x)) {
    saveRDS(x, output_file)
  }
}

error_log


#----------------------------------------------------------#
# combine into one multipolygon for easier processing later  -----
#----------------------------------------------------------#

map_files <- list.files(
  output_folder,
  pattern = "\\.rds$",
  full.names = TRUE
)

length(map_files)

mammals_raw <- map_files |>
  purrr::map(readRDS) |>
  do.call(rbind, args = _)

length(unique(mammals_raw$sciname))

mammals_raw <- sf::st_as_sf(mammals_raw)
#----------------------------------------------------------#
# write as gpkg  -----
#----------------------------------------------------------#
sf::st_write(
  mammals_raw,
  paste0(data_storage_path, "Datasets/species_list/MDD_downloads/mammals_raw.gpkg"),
  layer = "hkh_mammals",
  delete_layer = TRUE
)

