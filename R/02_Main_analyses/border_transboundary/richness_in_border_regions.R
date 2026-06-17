library(terra)
library(sf)
library(dplyr)
library(tibble)


#---------------------------------------------#
# load raster files
#---------------------------------------------#

species_richness_total <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/total_species_richness.tif"))
elev_range             <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/elev_weighted.tif"))
smallest_range         <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"))
HKH_only               <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"))
uniqueness             <- rast(file.path(data_storage_path, "Output/uniqueness/r_lcbd_HKH_new.tif"))

#---------------------------------------------#
# prepare border polygon
#---------------------------------------------#

border_segments <- sf::st_read(paste0(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp"))
plot(border_segments$geom)

# create 10km or 100 km ? buffer around each segment
buffer_dist <- 100000 

segment_buffers <- sf::st_buffer(border_segments, dist = buffer_dist)


border_poly <- segment_buffers |>
  st_make_valid() |>
  st_union()

border_v <- terra::vect(border_poly)

#---------------------------------------------#
# percent of top raster cells inside border
#---------------------------------------------#


top_cell_summary <- bind_rows(
  percent_top_cells_in_border(species_richness_total, border_v, 0.05, "Species richness"),
  percent_top_cells_in_border(smallest_range,         border_v, 0.05, "Smallest range"),
  percent_top_cells_in_border(elev_range,             border_v, 0.05, "Smallest elev. range"),
  percent_top_cells_in_border(HKH_only,               border_v, 0.05, "HKH-only species"),
  percent_top_cells_in_border(uniqueness,             border_v, 0.05, "Uniqueness")
)

top_cell_summary

