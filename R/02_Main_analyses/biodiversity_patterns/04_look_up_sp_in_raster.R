library(terra)
library(Matrix)

# Load configuration file (packages, functions, data_storage_path)
source(here::here("R/00_Config_file.R"))

out_matrix_dir <- file.path(
  data_storage_path,
  "Output/community_matrix"
)
# load
comm_sparse <- readRDS(file.path(out_matrix_dir, "comm_sparse_HKH_new.rds"))
grid_info_final <- readRDS(file.path(out_matrix_dir, "grid_info_HKH_new.rds"))

template <- rast(file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif"))

# create raster where values cell IDs
cell_id_raster <- template
values(cell_id_raster) <- NA_integer_
values(cell_id_raster)[grid_info_final$cell] <- grid_info_final$cell

writeRaster(
  cell_id_raster,
  file.path(data_storage_path, "Datasets/DEM_HKH/cell_id_HKH.tif"),
  overwrite = TRUE,
  datatype = "INT4S"
)


# look up species communites with cell id or coordinates
get_species_by_cell_id(4784673)


get_species_by_xy(88.09,27.35)
