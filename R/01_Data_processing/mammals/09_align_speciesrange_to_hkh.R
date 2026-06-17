
# for community matrix was super slow, species ranges need to be aligned to hkh raster first

library(Matrix)

source(here::here("R/00_Config_file.R"))

#---------------------------------------------#
# get species raster files
#---------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/full_species_LS.xlsx")
)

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
# align species files to HKH raster 
#---------------------------------------------#

template <- rast(
  file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif")
)

out_dir <- file.path(data_storage_path, "Datasets/species_list/rasterfiles_HKH_aligned")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

for(i in seq_along(files_subset)) {
  
  rfile <- files_subset[i]
  out_file <- file.path(out_dir, basename(rfile))
  
  if (file.exists(out_file)) next
  
  message("Aligning ", i, "/", length(files_subset), ": ", basename(rfile))
  
  r <- terra::rast(rfile)
  
  if (terra::crs(r) != terra::crs(template) || any(terra::res(r) != terra::res(template))) {
    r <- terra::resample(r, template, method = "near")
  } else {
    r <- terra::crop(r, template)
    r <- terra::extend(r, template)
  }
  
  r <- terra::mask(r, template)
  r <- r > 0
  
  terra::writeRaster(
    r,
    out_file,
    overwrite = TRUE,
    datatype = "INT1U"
  )
}
