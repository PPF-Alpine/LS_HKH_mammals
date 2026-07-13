# Load configuration file
source(here::here("R/00_Config_file.R"))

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


plot(biodiv_imp)


#----------------------------------------------------------#
# extract within border regions 
#----------------------------------------------------------#
border_segments <- sf::st_read(
  file.path(
    data_storage_path,
    "Output/transboundary/borders_segments_100_countrypairs.shp"
  )
)

# project to equal-area CRS with metre units
border_segments_ea <- st_transform(border_segments, 8857)

buffer_dist <- 10000 # 10 km

segment_buffers <- border_segments_ea |>
  st_buffer(dist = buffer_dist) |>
  mutate(ID = row_number())

# transform back to raster CRS
segment_buffers <- st_transform(
  segment_buffers,
  crs(clim_velocity_temp)
)

segment_buffers_v <- terra::vect(segment_buffers)
#----------------------------------------------------------#
# extract values within buffer  
#----------------------------------------------------------#
border_df <- bind_rows(
  extract_border_values(
    biodiv_imp,
    "Biodiversity importance",
    segment_buffers_v
  ),
  extract_border_values(
    clim_velocity_temp,
    "Climate velocity",
    segment_buffers_v
  ),
  extract_border_values(
    hfi,
    "Human footprint",
    segment_buffers_v
  )
)



# full region 
full_df <- bind_rows(
  extract_raster_values(
    biodiv_imp,
    "Biodiversity importance",
    "Full HKH"
  ),
  extract_raster_values(
    clim_velocity_temp,
    "Climate velocity",
    "Full HKH"
  ),
  extract_raster_values(
    hfi,
    "Human footprint",
    "Full HKH"
  )
)




#----------------------------------------------------------#
# combine density plots for border vs non border region
#----------------------------------------------------------#
dens_df_region <- bind_rows(full_df, border_df) |>
  filter(is.finite(value)) |>
  mutate(
    region = factor(region, levels = c("Full HKH", "Border region")),
    variable = factor(
      variable,
      levels = c(
        "Biodiversity importance",
        "Climate velocity",
        "Human footprint"
      )
    )
  )


tail_stats <- dens_df_region |>
  group_by(variable, region) |>
  summarise(  median = median(value, na.rm = TRUE),
    q90 = quantile(value, 0.90),
    q95 = quantile(value, 0.95),
    q99 = quantile(value, 0.99),
    max = max(value),
    .groups = "drop"
  )

tail_stats

#----------------------------------------------------------#
# boxplots
#----------------------------------------------------------#
cols <- c(
  "Full HKH" = "#b8d6be",
  "Border region" = "#a5add3"
)

plot <- ggplot(
  dens_df_region,
  aes(x = region, y = value, fill = region)
) +
  geom_violin(
    alpha = 0.8,
    trim = TRUE,
    colour = NA
  ) +
  geom_boxplot(
    aes(colour = region),
    width = 0.15,
    outlier.shape = NA
  ) +
  scale_fill_manual(values = cols) +
  scale_colour_manual(values = cols) +
  facet_wrap(
    ~variable,
    scales = "free_y",
    ncol = 3
  ) +
  stat_summary(
    fun = median,
    geom = "point",
    size = 2,
    colour = "darkgrey"
  )+
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    legend.position = "none",
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    strip.text = element_text(size = 13)
  ) +
  labs(
    x = NULL,
    y = "Raster value"
  )

plot
#---------------------------------------------#
# save plot 
#---------------------------------------------#
ggsave(
  filename = paste0(
    data_storage_path,
    "Output/priority_indices/border_vs_full_distr.png"
  ),
  plot = plot,
  width = 10,
  height = 5,
  dpi = 300
)

