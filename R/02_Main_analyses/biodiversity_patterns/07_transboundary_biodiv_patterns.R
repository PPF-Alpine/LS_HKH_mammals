
# pkgs
library(terra)        # you already use this
library(tidyterra)    # ggplot geoms for terra rasters
library(ggplot2)
library(patchwork)    # to arrange plots
library(sf)
#---------------------------------------------#
# load files
#---------------------------------------------#
source(here::here("R/00_Config_file_HKH.R"))


species_richness_total<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/total_species_richness.tif"))
elev_range<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/elev_weighted.tif"))
smallest_range <-rast(paste0(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"))
HKH_only<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"))
uniqueness <- rast(paste0(data_storage_path, "Output/uniqueness/r_lcbd_HKH_new.tif"))

#---------------------------------------------#
# get border segments 
#---------------------------------------------#

# border segments and create buffer around each segment
border_segments <- sf::st_read(paste0(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp"))
plot(border_segments$geom)

# create 10km or 100 km ? buffer around each segment
buffer_dist <- 100000 

segment_buffers <- sf::st_buffer(border_segments, dist = buffer_dist)

#---------------------------------------------#
# prep raster
#---------------------------------------------#

biodiv_dims <- c(
  species_richness_total,
  smallest_range,
  elev_range,
  HKH_only,
  uniqueness
)

names(biodiv_dims) <- c(
  "Species richness",
  "Smallest range",
  "Smallest elev. range",
  "HKH-only species",
  "Uniqueness"
)

# make sure buffers have an ID
segment_buffers <- segment_buffers |>
  mutate(ID = row_number())

border_segments <- border_segments |>
  mutate(ID = row_number())

# convert buffers to terra vector
segment_buffers_v <- terra::vect(segment_buffers)

#---------------------------------------------#
# extract
#---------------------------------------------#

# extract mean values per buffer
biodiv_buffer_mean <- terra::extract(
  biodiv_dims,
  segment_buffers_v,
  fun = mean,
  na.rm = TRUE
)

# extract 90th percentile values per buffer
biodiv_buffer_q90 <- terra::extract(
  biodiv_dims,
  segment_buffers_v,
  fun = function(x, na.rm = TRUE)
    quantile(x, 0.9, na.rm = na.rm),
  na.rm = TRUE
)

# extract mean values per buffer
biodiv_buffer_median <- terra::extract(
  biodiv_dims,
  segment_buffers_v,
  fun = median,
  na.rm = TRUE
)

#---------------------------------------------#
# join and save
#---------------------------------------------#

# join all calculations to polygons
transboundary_biodiv_patterns <- border_segments |>
  left_join(biodiv_buffer_mean, by = "ID") |>
  left_join(biodiv_buffer_median, by = "ID") |>
  left_join(biodiv_buffer_q90, by = "ID")


out_file <- file.path(
  data_storage_path,
  "Output/transboundary/transboundary_biodiv_patterns.gpkg"
)

sf::st_write(
  transboundary_biodiv_patterns,
  out_file,
  layer = "transboundary_biodiv_patterns",
  delete_layer = TRUE
)

plot(transboundary_biodiv_patterns["Smallest range.x"])
