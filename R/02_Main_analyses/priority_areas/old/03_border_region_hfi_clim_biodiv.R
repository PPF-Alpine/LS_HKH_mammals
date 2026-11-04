library(sf)
#----------------------------------------------------------#
# load rasters 
#----------------------------------------------------------#

biodiv_imp <- rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_equal_weighted.tif")
)

clim_velocity_temp <- rast(
  file.path(data_storage_path, "Datasets/climate_shift/clim_velocity/clim_velocity_temp_capped.tif")
)

hfi <- rast(
  file.path(data_storage_path, "Datasets/hfi/hfi_hkh.tif")
)

border_segments <- sf::st_read(
  file.path(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp")
)

border_segments <- sf::st_transform(border_segments, crs(clim_velocity_temp))

#----------------------------------------------------------#
# resample 
#----------------------------------------------------------#
template <- clim_velocity_temp

biodiv_rs <- crop(biodiv_imp, template)
biodiv_rs <- resample(biodiv_rs, template, method = "bilinear")

hfi_rs <- crop(hfi, template)
hfi_rs <- resample(hfi_rs, template, method = "bilinear")

template[!is.na(template)] <- 1

hfi_rs[is.na(hfi_rs)] <- 0
hfi_rs <- mask(hfi_rs, template)

layers <- c(
  biodiv_rs,
  hfi_rs,
  clim_velocity_temp
)

names(layers) <- c(
  "biodiversity",
  "hfi",
  "clim_velocity"
)

buffer_dist <- 10000
#----------------------------------------------------------#
# create buffer around segments  
#----------------------------------------------------------#
segment_buffers <- border_segments |>
  st_buffer(dist = buffer_dist) |>
  st_make_valid() |>
  st_transform(crs(layers)) |>
  mutate(ID = row_number())

segment_buffers_v <- terra::vect(segment_buffers)


#----------------------------------------------------------#
# extract values within buffer  
#----------------------------------------------------------#
vals <- terra::extract(
  layers,
  segment_buffers_v
)

#----------------------------------------------------------#
# summarise for each seg id mean, median and q90 
#----------------------------------------------------------#
buffer_stats <- vals |>
  group_by(ID) |>
  summarise(
    across(
      c(biodiversity, hfi, clim_velocity),
      list(
        mean = ~ mean(.x, na.rm = TRUE),
        median = ~ median(.x, na.rm = TRUE),
        q90 = ~ quantile(.x, probs = 0.9, na.rm = TRUE)
      ),
      .names = "{.col}_{.fn}"
    ),
    n = sum(!is.na(biodiversity)),
    .groups = "drop"
  )

#----------------------------------------------------------#
# save as xlsx
#----------------------------------------------------------#

writexl::write_xlsx(buffer_stats,paste0(data_storage_path,"Output/priority_indices/dataframes/buffer_stats_border.xlsx"))


