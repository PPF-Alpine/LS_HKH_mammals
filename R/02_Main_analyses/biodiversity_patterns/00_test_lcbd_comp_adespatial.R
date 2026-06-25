#---------------------------------------------#
# LCBD uniqueness using adespatial
#---------------------------------------------#


library(terra)
library(Matrix)
library(dplyr)
library(ggplot2)
library(adespatial)

source(here::here("R/00_Config_file.R"))

#---------------------------------------------#
# load comm data
#---------------------------------------------#
matrix_cell_id_raster <- template
values(matrix_cell_id_raster) <- NA

# row IDs of comm_sparse / grid_info_final
matrix_row_id <- seq_len(nrow(grid_info))

# place matrix row IDs into original template cell positions
matrix_cell_id_raster[grid_info$cell] <- matrix_row_id

plot(matrix_cell_id_raster)


writeRaster(
  matrix_cell_id_raster,
  file.path(data_storage_path, "Output/community_matrix/species_matrix_cell_ids.tif"),
  overwrite = TRUE,
  datatype = "INT4U"
)
