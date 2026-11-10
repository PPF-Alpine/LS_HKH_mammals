source(here::here("R/00_Config_file.R"))

#----------------------------------------------------------#
# Load tertile rasters
#----------------------------------------------------------#

# species list
species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list",
    "species_list_HKH_mammals_ANALYSES.xlsx"))


# Read HKH boundary
hkh_shape <- st_read(
  "~/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/HKH_boundary/HKH_boundary.shp")


# load tertile rasters 
biodiv_tertiles <- rast(
  file.path(
    data_storage_path,
    "Output/biodiv_dimensions/biodiv_importance_tertiles.tif"))

hfi_tertiles <- rast(
  file.path(
    data_storage_path,
    "Datasets/hfi/hfi_hkh_tertiles.tif"))

climate_tertiles <- rast(
  file.path(
    data_storage_path,
    "Datasets/temp_velocity/velocity_temp_tertiles.tif"))

# 
compareGeom(
  biodiv_tertiles,
  hfi_tertiles,
  climate_tertiles,
  stopOnError = TRUE
)

layers <- c(
  biodiv_tertiles,
  hfi_tertiles,
  climate_tertiles
)

names(layers) <- c(
  "biodiversity",
  "hfi",
  "clim_velocity"
)

# borders + buffer 
border_buffers <- st_read(
  file.path(
    data_storage_path,
    "Datasets/GADM/segment_buffers_10_GADM.shp"),quiet = TRUE)

#==========================================================#
# extract prio areas within border buffers (raster)
#==========================================================#

# Match the buffer CRS to the raster CRS
border_buffers_raster <- border_buffers |>
  st_transform(terra::crs(layers)) |>
  terra::vect()

# Keep cells whose centres fall inside a border buffer
border_tertiles <- terra::crop(
  layers,
  border_buffers_raster,
  mask = TRUE,
  touches = FALSE
)

# Access individual layers
border_tertiles$biodiversity
border_tertiles$hfi
border_tertiles$clim_velocity

writeRaster(border_tertiles,file.path(data_storage_path, "Output/synthesis/border_tertiles.tif"))


# with extra buffer for map 
extra_buffer_km <- 10

# Widen the existing border buffers for the map.
# In lon/lat, terra::buffer() takes the width in metres.
border_buffers_map <- border_buffers |>
  sf::st_transform(4326) |>
  terra::vect() |>
  terra::buffer(width = extra_buffer_km * 1000) |>
  terra::project(terra::crs(layers))

border_tertiles_map <- terra::crop(
  layers,
  border_buffers_map,
  mask = TRUE,
  touches = FALSE
)

plot(border_tertiles_map)
terra::writeRaster(
  border_tertiles_map,
  file.path(data_storage_path, "Output/synthesis/border_tertiles_map_buffer.tif")
)
