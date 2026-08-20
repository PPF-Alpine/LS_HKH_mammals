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
# combine species richness (top)
# and biodiversity metrics below
#---------------------------------------------#

# optional: add panel labels
p_total_full2 <- p_total_full +
  labs(tag = "A") +
  theme(
    plot.tag = element_text(size = 16, face = "bold"),
    plot.tag.position = c(0.02, 0.98)
  )

p_small_full2 <- p_small_log_full +
  labs(tag = "B") +
  theme(
    plot.tag = element_text(size = 16, face = "bold"),
    plot.tag.position = c(0.02, 0.98)
  )

p_elev_full2 <- p_elev_full +
  labs(tag = "C") +
  theme(
    plot.tag = element_text(size = 16, face = "bold"),
    plot.tag.position = c(0.02, 0.98)
  )

p_hkh_full2 <- p_hkh_full +
  labs(tag = "D") +
  theme(
    plot.tag = element_text(size = 16, face = "bold"),
    plot.tag.position = c(0.02, 0.98)
  )

p_uniq_full2 <- p_uniq_full +
  labs(tag = "E") +
  theme(
    plot.tag = element_text(size = 16, face = "bold"),
    plot.tag.position = c(0.02, 0.98)
  )


# bottom two rows
metric_rows <-
  (p_small_full2 | p_elev_full2) /
  (p_hkh_full2   | p_uniq_full2)


# final figure
final_plot_combined <-
  p_total_full2 /
  metric_rows +
  plot_layout(
    heights = c(0.8, 1.6)
  )

final_plot_combined

#---------------------------------------------#
# save
#---------------------------------------------#

out_fig_dir <- file.path(data_storage_path, "Output/biodiv_dimensions")

ggsave(
  filename = file.path(out_fig_dir, "SR_biodiv_metrics.jpeg"),
  plot = final_plot_combined,
  width = 12,
  height = 12,
  dpi = 300
)
