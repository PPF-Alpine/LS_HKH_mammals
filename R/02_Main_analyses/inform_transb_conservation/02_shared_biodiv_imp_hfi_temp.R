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

segment_lookup <- tibble::tibble(
  ID = seq_len(nrow(border_segments)),
  seg_id = border_segments$seg_id,
  country_pair = border_segments$cntry_p
)

segment_pairs <- segment_lookup |>
  distinct(seg_id, country_pair)

vals <- terra::extract(layers, segment_buffers_v, cells = TRUE)

tertile_labels <- c("Low", "Medium", "High")

# 
segment_overlap <- vals |>
  left_join(segment_lookup |> select(ID, seg_id), by = "ID") |>
  filter(
    if_all(
      c(biodiversity, clim_velocity, hfi),
      ~ .x %in% 1:3
    )
  ) |>
  distinct(seg_id, cell, biodiversity, clim_velocity, hfi) |>
  count(seg_id, biodiversity, clim_velocity, hfi, name = "n_cells") |>
  group_by(seg_id) |>
  mutate(
    n_valid_cells = sum(n_cells),
    pct_cells = 100 * n_cells / n_valid_cells
  ) |>
  ungroup() |>
  mutate(
    across(
      c(biodiversity, clim_velocity, hfi),
      ~ factor(.x, levels = 1:3, labels = tertile_labels, ordered = TRUE)
    )
  ) |>
  left_join(segment_pairs, by = "seg_id", relationship = "many-to-one") |>
  relocate(country_pair, .after = seg_id) |>
  arrange(seg_id, desc(n_cells))

# 
high_overlap <- segment_overlap |>
  filter(
    biodiversity == "High",
    clim_velocity == "High",
    hfi == "High"
  ) |>
  arrange(desc(pct_cells))

high_overlap


high_biodiv_border_cells <- vals |>
  filter(
    biodiversity == 3,
    hfi %in% 1:3,
    clim_velocity %in% 1:3
  ) |>
  distinct(cell, hfi, clim_velocity)

overall_border_overlap <- high_biodiv_border_cells |>
  summarise(
    n_high_biodiv_cells = n(),
    n_high_hfi = sum(hfi == 3),
    n_high_temp_velocity = sum(clim_velocity == 3),
    pct_high_hfi = 100 * n_high_hfi / n_high_biodiv_cells,
    pct_high_temp_velocity = 100 * n_high_temp_velocity / n_high_biodiv_cells
  )

overall_border_overlap
#----------------------------------------------------------#
# save as xlsx
#----------------------------------------------------------#

writexl::write_xlsx(buffer_stats,paste0(data_storage_path,"Output/priority_indices/dataframes/buffer_stats_border.xlsx"))


