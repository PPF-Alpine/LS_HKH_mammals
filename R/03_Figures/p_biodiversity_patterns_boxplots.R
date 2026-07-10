# pkgs
library(terra)
library(tidyterra)
library(ggplot2)
library(patchwork)
library(sf)
library(dplyr)
library(grid)

source(here::here("R/00_Config_file_HKH.R"))

#---------------------------------------------#
# load raster files
#---------------------------------------------#

species_richness_total <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/total_species_richness.tif"))
elev_range             <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/elev_weighted.tif"))
smallest_range         <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"))
smallest_range_log <- log1p(smallest_range)
HKH_only               <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"))
uniqueness             <- rast(file.path(data_storage_path, "Output/uniqueness/r_lcbd_HKH_new.tif"))

crs(species_richness_total)

#----------------------------------------------------------#
#get border   
#----------------------------------------------------------#
border_segments <- sf::st_read(paste0(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp"))
# project borders to a metric CRS
border_segments_m <- st_transform(border_segments, 8857) # Equal Earth, meters

# create 10 km buffer
segment_buffers_m <- st_buffer(border_segments_m, dist = 10000)

# union buffers
border_poly_m <- segment_buffers_m |>
  st_make_valid() |>
  st_union()

# transform back to raster CRS
border_poly <- st_transform(border_poly_m, crs(species_richness_total))

# convert to terra vector
border_v <- terra::vect(border_poly)
#----------------------------------------------------------#
# extract values within buffer  
#----------------------------------------------------------#
border_df <- bind_rows(
  extract_border_values(
    species_richness_total,
    "Species richness",
    border_v
  ),
  extract_border_values(
    elev_range,
    "Narrow elevational range",
    border_v
  ),
  extract_border_values(
    smallest_range_log,
    "Small geographic range",
    border_v
  ),
  extract_border_values(
    HKH_only,
    "HKH endemics",
    border_v
  ),
  extract_border_values(
    uniqueness,
    "Uniqueness",
    border_v
  )
)

#----------------------------------------------------------#
# extract values across full HKH  
#----------------------------------------------------------#

full_df <- bind_rows(
  extract_raster_values(
    species_richness_total,
    "Species richness",
    "Full HKH"
  ),
  extract_raster_values(
    elev_range,
    "Narrow elevational range",
    "Full HKH"
  ),
  extract_raster_values(
    smallest_range_log,
    "Small geographic range",
    "Full HKH"
  ),
  extract_raster_values(
    HKH_only,
    "HKH endemics",
    "Full HKH"
  ),
  extract_raster_values(
    uniqueness,
    "Uniqueness",
    "Full HKH"
  )
)
#----------------------------------------------------------#
# combine density plots for border vs non border region
#----------------------------------------------------------#
dens_df_region <- bind_rows(full_df, border_df) |>
  filter(is.finite(value)) |>
  mutate(
    region = factor(
      region,
      levels = c("Full HKH", "Border region")
    ),
    variable = factor(
      variable,
      levels = c(
        "Species richness",
        "Narrow elevational range",
        "Small geographic range",
        "HKH endemics",
        "Uniqueness"
      )
    )
  )


hotspot_df <- dens_df_region |>
  group_by(variable) |>
  mutate(
    hotspot_5 = value >= quantile(value, 0.95, na.rm = TRUE)
  ) |>
  ungroup()

hotspot_df |>
  group_by(variable, region) |>
  summarise(
    prop_hotspot = mean(hotspot_5),
    n_cells = n(),
    .groups = "drop"
  )

tail_stats <- dens_df_region |>
  group_by(variable, region) |>
  summarise(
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
  "Full HKH" = "#FDE725",
  "Border region" = "#21918C"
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
  stat_summary(
    fun = median,
    geom = "point",
    size = 2,
    colour = "darkgrey"
  ) +
  scale_fill_manual(values = cols) +
  scale_colour_manual(values = cols) +
  facet_wrap(
    ~variable,
    scales = "free_y",
    ncol = 3
  ) +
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
    "Output/biodiv_dimensions/biodiv_patterns_boxplot_log.png"
  ),
  plot = plot,
  width = 12,
  height = 8,
  dpi = 300
)

