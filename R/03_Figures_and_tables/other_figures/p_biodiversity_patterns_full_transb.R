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
smallest_range_log        <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/log_geo_weighted.tif"))
HKH_only               <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"))
uniqueness             <- rast(file.path(data_storage_path, "Output/uniqueness/r_lcbd_HKH_new.tif"))

# normalize from 0-1 smallest range, smallest range log, elev range, HKH only 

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

plot(uniquness_scaled)
#---------------------------------------------#
# load border biodiversity patterns
#---------------------------------------------#

transboundary_biodiv_patterns <- sf::st_read(
  file.path(data_storage_path, "Output/transboundary/transboundary_biodiv_patterns.gpkg"),
  layer = "transboundary_biodiv_patterns"
)

#---------------------------------------------#
# plot full biodiversity patterns
#---------------------------------------------#

plot_r <- function(r, title) {
  ggplot() +
    geom_spatraster(data = r) +
    scale_fill_viridis_c(
      na.value = NA,
      guide = guide_colorbar(title = NULL)
    ) +
    theme_minimal(base_size = 10) +
    labs(title = title, fill = NULL) +
    theme(
      axis.title = element_blank(),
      axis.text  = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank(),
      plot.title = element_text(hjust = 0.5),
      legend.position = "right"
    )
}

p_total_full <- plot_r(species_richness_total, "Total species richness")
p_small_log_full <- plot_r(smallest_range_log_scaled, "Smallest geo range (log)")
p_elev_full  <- plot_r(elev_range_scaled, "Smallest elev. range")
p_hkh_full   <- plot_r(HKH_only_scaled, "HKH-only species")
p_uniq_full  <- plot_r(uniquness_scaled, "Uniqueness")

final_plot_full <- 
  (
    (p_total_full | p_small_log_full) /
      (p_elev_full  | p_hkh_full) /
      (p_uniq_full  | plot_spacer())
  ) +
  plot_annotation(title = "Full HKH region") +
  theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))

final_plot_full
#---------------------------------------------#
# plot border biodiversity patterns
#---------------------------------------------#

plot_buffer_var <- function(sf_obj, var_name, title) {
  
  ggplot(sf_obj) +
    geom_sf(
      aes(color = .data[[var_name]]),
      linewidth = 0.8
    ) +
    scale_color_viridis_c(
      na.value = "grey90",
      guide = guide_colorbar(title = NULL)
    ) +
    labs(title = title) +
    theme_void() +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5, size = 11),
      legend.position = "right"
    )
}
names(transboundary_biodiv_patterns)
p_total_border <- plot_buffer_var(transboundary_biodiv_patterns, "Species.richness_median", "Species richness")
p_small_border <- plot_buffer_var(transboundary_biodiv_patterns, "Smallest.geo.range..log1p._median", "Smallest geo range (log)")
p_elev_border  <- plot_buffer_var(transboundary_biodiv_patterns, "Smallest.elev..range_median", "Smallest elev. range")
p_hkh_border   <- plot_buffer_var(transboundary_biodiv_patterns, "HKH.only.species_median", "HKH-only species")
p_uniq_border  <- plot_buffer_var(transboundary_biodiv_patterns, "Uniqueness_median", "Uniqueness")

plot(p_elev_border)
final_plot_border <- 
  (
    (p_total_border | p_small_border) /
      (p_elev_border  | p_hkh_border) /
      (p_uniq_border  | plot_spacer())
  ) +
  plot_annotation(title = "Transboundary buffer patterns") +
  theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))

plot(final_plot_border)
#---------------------------------------------#
# combine full region and border region
#---------------------------------------------#

# remove titles from right-column plots
remove_title <- theme(plot.title = element_blank())

p_total_border2 <- p_total_border + remove_title
p_small_border2 <- p_small_border + remove_title
p_elev_border2  <- p_elev_border  + remove_title
p_hkh_border2   <- p_hkh_border   + remove_title
p_uniq_border2  <- p_uniq_border  + remove_title

# keep titles only on left-column plots
p_total_full2 <- p_total_full
p_small_full2 <- p_small_log_full
p_elev_full2  <- p_elev_full
p_hkh_full2   <- p_hkh_full
p_uniq_full2  <- p_uniq_full

final_plot_combined <- wrap_plots(
  p_total_full2, p_total_border2,
  p_small_full2, p_small_border2,
  p_elev_full2,  p_elev_border2,
  p_hkh_full2,   p_hkh_border2,
  p_uniq_full2,  p_uniq_border2,
  ncol = 2,
  byrow = TRUE # labeling by column
) +
  plot_annotation(
    tag_levels = "a"
  ) +
  plot_layout(widths = c(1, 1))

final_plot_combined

#---------------------------------------------#
# save
#---------------------------------------------#

out_fig_dir <- file.path(data_storage_path, "Output/biodiv_dimensions")

ggsave(
  filename = file.path(out_fig_dir, "biodiversity_patterns_full_and_border.jpeg"),
  plot = final_plot_combined,
  width = 12,
  height = 12,
  dpi = 300
)
