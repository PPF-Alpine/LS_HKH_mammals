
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

# get grid information with coordinates at center of each cell
valid_cells <- !is.na(terra::values(template, mat = FALSE))
cell_ids <- which(valid_cells)
# 
grid_info <- tibble::tibble(
  cell = cell_ids,
  x = terra::xyFromCell(template, cell_ids)[, 1],
  y = terra::xyFromCell(template, cell_ids)[, 2]
)

#---------------------------------------------#
# species list 
#---------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_ANALYSES.xlsx")
)

#---------------------------------------------#
# read alligned raster files 
#---------------------------------------------#

# list raster files which have previously been aligned to HKH

files <- list.files(
  file.path(data_storage_path, "Datasets/species_list/rasterfiles_HKH_aligned"),
  pattern = "\\.tif$",
  full.names = TRUE,
  ignore.case = TRUE
)

raster_files <- tibble(
  file = files,
  sciname = basename(files) |>
    tools::file_path_sans_ext() |>
    str_extract("^[^_]+_[^_]+") |>
    str_replace_all("_", " ")) |>
  filter(sciname %in% species_list$species) |>
  distinct(sciname, .keep_all = TRUE)


# species of the list without an aligned raster drop out of the matrix
species_no_raster <- setdiff(species_list$species, raster_files$sciname)

if (length(species_no_raster) > 0) {
  warning(
    length(species_no_raster), " species of the list have no aligned ",
    "raster: ", stringr::str_c(species_no_raster, collapse = ", ")
  )
}

#---------------------------------------------#
# Create sparse matrix
#---------------------------------------------#

species_names <- raster_files$sciname
files_hkh <- raster_files$file

n_cells <- length(cell_ids)
n_species <- nrow(raster_files)

comm_sparse <- Matrix::Matrix(
  0,
  nrow = n_cells,
  ncol = n_species,
  sparse = TRUE
)

colnames(comm_sparse) <- species_names

#---------------------------------------------#
# Fill matrix
#---------------------------------------------#

# this takes some time.. 

t_comm <- system.time({
  
  for (i in seq_along(files_hkh)) {
    
    message(
      "Matrix ", i, "/", n_species,
      ": ", species_names[i]
    )
    
    r <- terra::rast(files_hkh[i])
    
    if (terra::nlyr(r) != 1) {
      stop("Expected one layer: ", files_hkh[i])
    }
    
    if (!terra::compareGeom(r, template, stopOnError = FALSE)) {
      stop("Raster grid does not match template: ", files_hkh[i])
    }
    
    presence <- terra::values(r, mat = FALSE) > 0
    presence[is.na(presence)] <- FALSE
    
    comm_sparse[, i] <- as.numeric(presence[cell_ids])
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


saveRDS(comm_sparse,file.path(out_matrix_dir, "comm_sparse_HKH_new.rds"))

saveRDS(
  grid_info_final,
  file.path(out_matrix_dir, "grid_info_HKH_new.rds"))
