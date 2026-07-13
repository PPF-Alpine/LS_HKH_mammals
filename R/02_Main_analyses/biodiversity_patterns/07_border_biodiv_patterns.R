
# pkgs
library(terra)        # you already use this
library(tidyterra)    # ggplot geoms for terra rasters
library(ggplot2)
library(patchwork)    # to arrange plots
library(sf)
#---------------------------------------------#
# load files
#---------------------------------------------#
source(here::here("R/00_Config_file.R"))


species_richness_total<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/total_species_richness.tif"))
elev_range<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/elev_weighted.tif"))
smallest_range <-rast(paste0(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"))
HKH_only<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"))
uniqueness <- rast(paste0(data_storage_path, "Output/uniqueness/r_lcbd_HKH_new.tif"))
log_smallest_range <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/log_geo_weighted.tif"))

elev_range_scaled <- (elev_range - global(elev_range, "min", na.rm = TRUE)[1,1]) /
  (global(elev_range, "max", na.rm = TRUE)[1,1] -
     global(elev_range, "min", na.rm = TRUE)[1,1])

smallest_range_log_scaled <- (smallest_range_log - global(smallest_range_log, "min", na.rm = TRUE)[1,1]) /
  (global(smallest_range_log, "max", na.rm = TRUE)[1,1] -
     global(smallest_range_log, "min", na.rm = TRUE)[1,1])

HKH_only_scaled <- (HKH_only - global(HKH_only, "min", na.rm = TRUE)[1,1]) /
  (global(HKH_only, "max", na.rm = TRUE)[1,1] -
     global(HKH_only, "min", na.rm = TRUE)[1,1])

uniquness_scaled <- (uniqueness - global(uniqueness, "min", na.rm = TRUE)[1,1]) /
  (global(uniqueness, "max", na.rm = TRUE)[1,1] -
     global(uniqueness, "min", na.rm = TRUE)[1,1])

#---------------------------------------------#
# get border segments 
#---------------------------------------------#

# border segments and create buffer around each segment
border_segments <- sf::st_read(paste0(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp"))
plot(border_segments$geom)

# is  Equal Earth Greenwich

# create 10km or 100 km ? buffer around each segment
buffer_dist <- 10000 

segment_buffers <- sf::st_buffer(border_segments, dist = buffer_dist)

#---------------------------------------------#
# prep raster
#---------------------------------------------#

biodiv_dims <- c(
  species_richness_total,
  smallest_range_log_scaled,
  elev_range_scaled,
  HKH_only_scaled,
  uniquness_scaled
)

names(biodiv_dims) <- c(
  "Species richness",
  "Smallest geo range (log1p)",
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
) |>
  rename_with(
    ~ paste0(.x, "_mean"),
    -ID
  )

# extract median values per buffer
biodiv_buffer_median <- terra::extract(
  biodiv_dims,
  segment_buffers_v,
  fun = median,
  na.rm = TRUE
) |>
  rename_with(
    ~ paste0(.x, "_median"),
    -ID
  )

# extract 90th percentile values per buffer
biodiv_buffer_q90 <- terra::extract(
  biodiv_dims,
  segment_buffers_v,
  fun = function(x, na.rm = TRUE) {
    quantile(x, probs = 0.9, na.rm = na.rm, names = FALSE)
  },
  na.rm = TRUE
) |>
  rename_with(
    ~ paste0(.x, "_q90"),
    -ID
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

