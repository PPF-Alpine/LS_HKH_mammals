
# for community matrix was super slow, species ranges need to be aligned to hkh raster first

library(terra)
library(dplyr)
library(stringr)
library(tibble)

source(here::here("R/00_Config_file.R"))

#---------------------------------------------#
# Select one raster per species
#---------------------------------------------#

species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx"
  )
) |>
  rename(sciname = species)

in_dir <- file.path(
  data_storage_path,
  "Datasets/species_list/rasterfiles"
)

files <- list.files(
  in_dir,
  pattern = "_elev_masked\\.tif$",
  full.names = TRUE
)

raster_files <- tibble(
  file = files,
  sciname = basename(files) |>
    str_remove("_elev_masked\\.tif$") |>
    str_replace_all("_", " ")
) |>
  filter(sciname %in% species_list$sciname) |>
  distinct(sciname, .keep_all = TRUE)

files_subset <- raster_files$file

message("Found ", length(files_subset), " unique species rasters.")

#---------------------------------------------#
# Reference grid and output folder
#---------------------------------------------#

template <- rast(
  file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif")
)

out_dir <- file.path(
  data_storage_path,
  "Datasets/species_list/rasterfiles_HKH_aligned"
)

#dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

#---------------------------------------------#
# Align and save
#---------------------------------------------#

for (i in seq_along(files_subset)) {
  
  rfile <- files_subset[i]
  out_file <- file.path(out_dir, basename(rfile))
  
  message(
    "Aligning ", i, "/", length(files_subset),
    ": ", basename(rfile)
  )
  
  r <- rast(rfile)
  
  if (!terra::same.crs(r, template)) {
    
    r <- terra::project(r, template, method = "near")
    
  } else if (!terra::compareGeom(r, template, stopOnError = FALSE)) {
    
    r <- terra::resample(r, template, method = "near")
    
  }
  
  # Assumes NA in the source species raster means absence
  r <- terra::ifel(is.na(r), 0, r > 0)
  
  # Restore NA outside HKH
  r <- terra::mask(r, template)
  
  terra::writeRaster(
    r,
    out_file,
    overwrite = TRUE,
    datatype = "INT1U",
    gdal = "COMPRESS=LZW"
  )
}
