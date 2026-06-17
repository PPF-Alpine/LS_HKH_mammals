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
HKH_only               <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"))
uniqueness             <- rast(file.path(data_storage_path, "Output/uniqueness/r_lcbd_HKH_new.tif"))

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
      plot.title = element_text(face = "bold", hjust = 0.5),
      legend.position = "right"
    )
}

p_total_full <- plot_r(species_richness_total, "Total species richness")
p_small_full <- plot_r(smallest_range, "Smallest range")
p_elev_full  <- plot_r(elev_range, "Smallest elev. range")
p_hkh_full   <- plot_r(HKH_only, "HKH-only species")
p_uniq_full  <- plot_r(uniqueness, "Uniqueness")

final_plot_full <- 
  (p_total_full | p_small_full) /
  (p_elev_full  | p_hkh_full) /
  (p_uniq_full  | plot_spacer()) +
  plot_annotation(title = "Full HKH region") &
  theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))

#---------------------------------------------#
# plot border biodiversity patterns
#---------------------------------------------#

plot_buffer_var <- function(sf_obj, var_name, title) {
  
  ggplot() +
    geom_sf(
      data = sf_obj,
      aes(fill = .data[[var_name]]),
      color = NA
    ) +
    scale_fill_viridis_c(
      na.value = NA,
      guide = guide_colorbar(
        title = NULL,
        barheight = unit(2.5, "cm"),
        barwidth  = unit(0.25, "cm")
      )
    ) +
    labs(title = title, fill = NULL) +
    theme_minimal(base_size = 9) +
    theme(
      axis.title = element_blank(),
      axis.text  = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank(),
      plot.title = element_text(face = "bold", hjust = 0.5, size = 11),
      legend.position = "right",
      legend.text = element_text(size = 7),
      plot.margin = margin(2, 2, 2, 2)
    )
}

p_total_border <- plot_buffer_var(transboundary_biodiv_patterns, "Species richness_median", "Species richness")
p_small_border <- plot_buffer_var(transboundary_biodiv_patterns, "Smallest range_median", "Smallest range")
p_elev_border  <- plot_buffer_var(transboundary_biodiv_patterns, "Smallest elev. range_median", "Smallest elev. range")
p_hkh_border   <- plot_buffer_var(transboundary_biodiv_patterns, "HKH-only species_median", "HKH-only species")
p_uniq_border  <- plot_buffer_var(transboundary_biodiv_patterns, "Uniqueness_median", "Uniqueness")

final_plot_border <- 
  (p_total_border | p_small_border) /
  (p_elev_border  | p_hkh_border) /
  (p_uniq_border  | plot_spacer()) +
  plot_annotation(title = "Transboundary buffer patterns") &
  theme(plot.title = element_text(size = 14, face = "bold", hjust = 0.5))

#---------------------------------------------#
# combine full region and border region
#---------------------------------------------#

final_plot_combined <- 
  final_plot_full | final_plot_border +
  plot_layout(widths = c(1, 1)) +
  plot_annotation(
    title = "Biodiversity patterns across the HKH and transboundary buffers"
  ) &
  theme(
    plot.title = element_text(size = 16, face = "bold", hjust = 0.5)
  )

# show
final_plot_combined

#---------------------------------------------#
# save
#---------------------------------------------#

out_fig_dir <- file.path(data_storage_path, "Output/figures")
dir.create(out_fig_dir, recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = file.path(out_fig_dir, "biodiversity_patterns_full_and_border.jpeg"),
  plot = final_plot_combined,
  width = 16,
  height = 12,
  dpi = 300
)