# pkgs
library(terra)
library(tidyterra)
library(ggplot2)
library(patchwork)
library(sf)
library(dplyr)
library(grid)

source(here::here("R/00_Config_file.R"))

#---------------------------------------------#
# load raster files
#---------------------------------------------#

species_richness_total <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/total_species_richness.tif"))
elev_range             <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/scaled_elev_01.tif"))
smallest_range         <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/scaled_geo_01.tif"))
smallest_range_log        <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/scaled_geo_log_01.tif"))
HKH_only               <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/scaled_hkh_01.tif"))
uniqueness             <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/scaled_uniq_01.tif"))


#---------------------------------------------#
# plot full biodiversity patterns
#---------------------------------------------#

palettes <- list(richness = c(
    "#440154", "#414487", "#2A788E",
    "#22A884", "#7AD151", "#FDE725"),
  geo = c(
    "#102A52", "#205D68", "#477F70",
    "#A4A052", "#D6AB68", "#F1CEB8", "#F3D6EB"),
  elev = c(
    "#173B5E",
    "#245F78",
    "#34888C",
    "#69ADA0",
    "#A8CDB4",
    "#DFEBD0"),hkh = c(
    "#FFF5B0", "#E8CF45", "#D99A22",
    "#B96017", "#843313", "#421B19"),
  uniq = c(
    "#24205C", "#284B83", "#477F9B",
    "#8FAFAF", "#D1D1BE", "#FFF0E5"))

p_total_full <- plot_biodiv_patterns(
  species_richness_total, "Total species richness",palettes$richness, scaled = FALSE)

p_small_log_full <- plot_biodiv_patterns(
  smallest_range_log, "Geographical range restriction (log)", palettes$geo)


p_elev_full <- plot_biodiv_patterns(
  elev_range, "Elevational range restriction ", palettes$geo)

p_hkh_full <- plot_biodiv_patterns(
  HKH_only, "HKH restriction", palettes$geo)

p_uniq_full <- plot_biodiv_patterns(
  uniqueness, "Community uniqueness", palettes$hkh)


final_plot_full <- ((p_total_full | p_small_log_full) /
    (p_elev_full | p_hkh_full) /
    (p_uniq_full | plot_spacer())) +
  plot_annotation(
    title = "Full HKH region",
    theme = theme(
      plot.title = element_text(
        size = 14,
        face = "bold",
        hjust = 0.5)))

final_plot_full


#---------------------------------------------#
# combine species richness (top)
# and biodiversity metrics below
#---------------------------------------------#

# 
p_total_full2 <- p_total_full +
  labs(tag = "A") +
  theme(
    plot.tag = element_text(size = 16, face = "bold"),
    plot.tag.position = c(0.02, 0.98))

p_small_full2 <- p_small_log_full +labs(tag = "B") +
  theme(
    plot.tag = element_text(size = 16, face = "bold"),
    plot.tag.position = c(0.02, 0.98))

p_elev_full2 <- p_elev_full +
  labs(tag = "C") +
  theme(
    plot.tag = element_text(size = 16, face = "bold"),
    plot.tag.position = c(0.02, 0.98))

p_hkh_full2 <- p_hkh_full +
  labs(tag = "D") +
  theme(
    plot.tag = element_text(size = 16, face = "bold"),
    plot.tag.position = c(0.02, 0.98))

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

out_fig_dir <- file.path(data_storage_path, "MS_FIG_TABL/Figures")

ggsave(
  filename = file.path(out_fig_dir, "FIG_03_biodiv_patterns.png"),
  plot = final_plot_combined,
  width = 12,
  height = 12,
  dpi = 400)

ggsave(
  filename = file.path(out_fig_dir, "FIG_03_biodiv_patterns.pdf"),
  plot = final_plot_combined,
  width = 12,
  height = 12,
  dpi = 400)

ggsave(
  filename = file.path(out_fig_dir, "FIG_03_biodiv_patterns.jpg"),
  plot = final_plot_combined,
  width = 12,
  height = 12,
  dpi = 400)

