library(sf)
#----------------------------------------------------------#
# load rasters 
#----------------------------------------------------------#

biodiv_imp <- rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_tertiles.tif")
)

clim_velocity_temp <- rast(
  file.path(data_storage_path, "Datasets/temp_velocity/velocity_temp_tertiles.tif")
)

hfi <- rast(
  file.path(data_storage_path, "Datasets/hfi/hfi_hkh_tertiles.tif")
)


# border segments
border_segments <- sf::st_read(
  file.path(data_storage_path, "Datasets/GADM/segment_buffers_10_GADM.shp")
)

border_segments <- sf::st_transform(border_segments, crs(clim_velocity_temp))

plot(border_segments$geometry)
#----------------------------------------------------------#
# combine layers 
#----------------------------------------------------------#

layers <- c(
  biodiv_imp,
  hfi,
  clim_velocity_temp
)

names(layers) <- c(
  "biodiversity",
  "hfi",
  "clim_velocity"
)

#----------------------------------------------------------#
# vectorize border buffers
#----------------------------------------------------------#

segment_buffers_v <- terra::vect(border_segments)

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

# how many % of cells within border regions fall within highest tertile of biodv importance ? 

#----------------------------------------------------------#
# save as xlsx
#----------------------------------------------------------#

writexl::write_xlsx(buffer_stats,paste0(data_storage_path,"Output/priority_indices/dataframes/buffer_stats_border.xlsx"))


