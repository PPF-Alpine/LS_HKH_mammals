
#---------------------------------------------#
# LCBD uniqueness
#---------------------------------------------#


library(terra)
library(Matrix)
library(dplyr)
library(ggplot2)

source(here::here("R/00_Config_file.R"))

#---------------------------------------------#
# load comm data
#---------------------------------------------#

out_matrix_dir <- file.path(
  data_storage_path,
  "Output/community_matrix"
)

comm_sparse <- readRDS(
  file.path(data_storage_path,
            "Output/community_matrix/comm_sparse_HKH_new.rds")
)

grid_info <- readRDS(
  file.path(data_storage_path,
            "Output/community_matrix/grid_info_HKH_new.rds")
)

template <- terra::rast(
  file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif")
)

stopifnot(nrow(comm_sparse) == nrow(grid_info))

#---------------------------------------------#
# compute lcbd rows = cells and columns  = species
#---------------------------------------------#

grid_lcbd <- compute_lcbd_sparse(
  comm = comm_sparse,
  grid = grid_info
)


grid_lcbd_minric <- compute_lcbd_sparse_minric(
  comm = comm_sparse,
  grid_info = grid_info,
  min_richness = 5
)
summary(grid_lcbd$LCBD)
summary(grid_lcbd$LCBD_pct)


#---------------------------------------------#
# create rasters 
#---------------------------------------------#
r_lcbd <- make_metric_raster(
  template = template,
  cell_ids = grid_lcbd$cell,
  values_vec = grid_lcbd$LCBD
)

r_lcbd_minric <- make_metric_raster(
  template = template,
  cell_ids = grid_lcbd_minric$cell,
  values_vec = grid_lcbd_minric$LCBD
)

r_lcbd_pct <- make_metric_raster(
  template = template,
  cell_ids = grid_lcbd$cell,
  values_vec = grid_lcbd$LCBD_pct
)

r_lcbd_hot5 <- make_metric_raster(
  template = template,
  cell_ids = grid_lcbd$cell,
  values_vec = as.numeric(grid_lcbd$LCBD_hotspot_5)
)

r_lcbd_hot1 <- make_metric_raster(
  template = template,
  cell_ids = grid_lcbd$cell,
  values_vec = as.numeric(grid_lcbd$LCBD_hotspot_1)
)

#---------------------------------------------#
# plot
#---------------------------------------------#

plot(r_lcbd, main = "LCBD / uniqueness")
plot(r_lcbd_pct, main = "LCBD percentile")
plot(r_lcbd_hot5, main = "Top 5% LCBD hotspots")

p <- ggplot(
  grid_lcbd,
  aes(x = richness, y = LCBD)
) +
  geom_point(alpha = 0.2, size = 0.4) +
  theme_minimal() +
  labs(
    x = "Species richness",
    y = "LCBD",
    title = "Richness vs LCBD"
  )

print(p)

# Replace lcbd_result with the output of your function
ggplot2::ggplot(
  grid_lcbd,
  ggplot2::aes(x = richness, y = LCBD)
) +
  ggplot2::geom_bin_2d(bins = 60) +
  ggplot2::scale_fill_viridis_c(trans = "log10") +
  ggplot2::theme_classic()
#---------------------------------------------#
# save
#---------------------------------------------#

saveRDS(
  grid_lcbd,
  file.path(data_storage_path,
            "Output/uniqueness/grid_lcbd_HKH_new.rds")
)

terra::writeRaster(
  r_lcbd,
  file.path(data_storage_path,
            "Output/uniqueness/r_lcbd_HKH_new.tif"),
  overwrite = TRUE
)

