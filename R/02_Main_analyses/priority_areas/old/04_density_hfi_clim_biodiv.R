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
# Extract values
#----------------------------------------------------------#

set.seed(123)

n_sample <- 1000000

biodiv_vals <- spatSample(
  biodiv_imp,
  size = n_sample,
  method = "regular",
  na.rm = TRUE,
  values = TRUE
)[,1]



clim_vals <- spatSample(
  clim_velocity_temp,
  size = n_sample,
  method = "regular",
  na.rm = TRUE,
  values = TRUE
)[,1]



hfi_vals <- spatSample(
  hfi,
  size = n_sample,
  method = "regular",
  na.rm = TRUE,
  values = TRUE
)[,1]

#----------------------------------------------------------#
# dataframe
#----------------------------------------------------------#

dens_df <- bind_rows(
  tibble(value = biodiv_vals,
         variable = "Biodiversity importance"),
  tibble(value = clim_vals,
         variable = "Climate velocity"),
  tibble(value = hfi_vals,
         variable = "Human footprint")
)

dens_df_clean <- dens_df |>
  filter(is.finite(value))

#----------------------------------------------------------#
# Density plot
#----------------------------------------------------------#

ggplot(
  dens_df_clean,
  aes(x = value, fill = variable, colour = variable)
) +
  geom_density(alpha = 0.3, linewidth = 1) +
  facet_wrap(~variable, scales = "free", ncol = 1) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    legend.position = "none",
    axis.title = element_text(size = 14),
    strip.text = element_text(size = 13)
  ) +
  labs(
    x = "Raster value",
    y = "Density"
  )

#----------------------------------------------------------#
# extract within border regions 
#----------------------------------------------------------#
border_segments <- sf::st_read(
  file.path(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp")
)

border_segments <- sf::st_transform(border_segments, crs(clim_velocity_temp))

buffer_dist <- 10000
#----------------------------------------------------------#
# create buffer around segments  
#----------------------------------------------------------#
segment_buffers <- border_segments |>
  st_buffer(dist = buffer_dist) |>
  mutate(ID = row_number())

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
  tibble(
    value = biodiv_vals,
    variable = "Biodiversity importance",
    region = "Full HKH"
  ),
  tibble(
    value = clim_vals,
    variable = "Climate velocity",
    region = "Full HKH"
  ),
  tibble(
    value = hfi_vals,
    variable = "Human footprint",
    region = "Full HKH"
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

#----------------------------------------------------------#
# density plot 
#----------------------------------------------------------#
ggplot(
  dens_df_region,
  aes(
    x = value,
    fill = region,
    colour = region
  )
) +
  geom_density(alpha = 0.25, linewidth = 1) +
  facet_wrap(~variable, scales = "free", ncol = 1) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    legend.position = "top",
    legend.title = element_blank(),
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    strip.text = element_text(size = 13)
  ) +
  labs(
    x = "Raster value",
    y = "Density"
  )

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

