

library(Matrix)

source(here::here("R/00_Config_file.R"))


#---------------------------------------------#
# build HKH community matrix from aligned rasters
#---------------------------------------------#

library(terra)
library(dplyr)
library(stringr)
library(Matrix)

source(here::here("R/00_Config_file.R"))

#---------------------------------------------#
# template
#---------------------------------------------#

template <- rast(
  file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif")
)

valid_cells <- !is.na(values(template))

grid_info <- as.data.frame(template, cells = TRUE, xy = TRUE, na.rm = FALSE) |>
  select(cell, x, y) |>
  filter(cell %in% which(valid_cells))

#---------------------------------------------#
# get aligned species files
#---------------------------------------------#

aligned_dir <- file.path(
  data_storage_path,
  "Datasets/species_list/rasterfiles_HKH_aligned"
)

files_hkh <- list.files(
  aligned_dir,
  pattern = "\\.tif$",
  full.names = TRUE
)

files_hkh <- sort(files_hkh)

message("Found ", length(files_hkh), " aligned species rasters.")

species_names <- basename(files_hkh) |>
  tools::file_path_sans_ext() |>
  str_remove("_elev_masked$")

#---------------------------------------------#
# create sparse matrix 
#---------------------------------------------#

n_cells <- sum(valid_cells)
n_species <- length(files_hkh)

comm_sparse <- Matrix::Matrix(
  0,
  nrow = n_cells,
  ncol = n_species,
  sparse = TRUE
)

colnames(comm_sparse) <- species_names

#---------------------------------------------#
# fill matrix
#---------------------------------------------#

t_comm <- system.time({
  
  for(i in seq_along(files_hkh)) {
    
    message("Matrix ", i, "/", length(files_hkh), ": ", species_names[i])
    
    r <- terra::rast(files_hkh[i])
    
    # safety check
    if (!terra::compareGeom(r, template, stopOnError = FALSE)) {
      stop("Raster geometry does not match template: ", files_hkh[i])
    }
    
    presence <- terra::values(r) > 0
    presence[is.na(presence)] <- FALSE
    
    comm_sparse[, i] <- presence[valid_cells]
    
    rm(r, presence)
    gc()
  }
})

t_comm

#---------------------------------------------#
# remove empty cells
#---------------------------------------------#

richness <- Matrix::rowSums(comm_sparse)
keep <- richness > 0

comm_sparse <- comm_sparse[keep, , drop = FALSE]
grid_info_final <- grid_info[keep, , drop = FALSE]

stopifnot(nrow(comm_sparse) == nrow(grid_info_final))

#---------------------------------------------#
# checks
#---------------------------------------------#

dim(comm_sparse)
summary(Matrix::rowSums(comm_sparse))
summary(Matrix::colSums(comm_sparse))

#---------------------------------------------#
# save
#---------------------------------------------#

out_matrix_dir <- file.path(
  data_storage_path,
  "Output/community_matrix"
)

dir.create(out_matrix_dir, recursive = TRUE, showWarnings = FALSE)

saveRDS(
  comm_sparse,
  file.path(out_matrix_dir, "comm_sparse_HKH_new.rds")
)

saveRDS(
  grid_info_final,
  file.path(out_matrix_dir, "grid_info_HKH_new.rds")

)


terra::writeRaster(
  template,
  file.path(data_storage_path,"Datasets/DEM_HKH/template_HKH.tif"),
  overwrite = TRUE
)
