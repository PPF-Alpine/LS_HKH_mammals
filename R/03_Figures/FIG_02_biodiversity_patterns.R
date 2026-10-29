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
elev_range             <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/scaled_elev_01.tif"))
smallest_range         <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/scaled_geo_01.tif"))
smallest_range_log        <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/scaled_geo_log_01.tif"))
HKH_only               <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/scaled_hkh_01.tif"))
uniqueness             <- rast(file.path(data_storage_path, "Output/biodiv_dimensions/scaled_uniq_01.tif"))


#---------------------------------------------#
# plot full biodiversity patterns
#---------------------------------------------#

# self defined 

palettes <- list(
  richness = c("#F0F4FA", "#A4BEDA", "#507EAC", "#345D89", "#173B65"),
  geo      = c("#EDF6F3", "#A0CEC0", "#439A89", "#2C796C", "#15594F"),
  elev     = c("#FFF5E6", "#EBC58C", "#C58A40", "#A36D2D", "#805019"),
  hkh      = c("#F4F0F7", "#C4B0D5", "#9170AD", "#71408E", "#50306E"),
  uniq     = c("#FCF0F2", "#E4ACBA", "#BE647F", "#9C4964", "#792D49")
)



p_total_full <- plot_biodiv_patterns(
  species_richness_total, "Total species richness",palettes$richness, scaled = FALSE
)

p_small_log_full <- plot_biodiv_patterns(
  smallest_range_log, "Geographical range restriction (log)", palettes$geo
)


p_elev_full <- plot_biodiv_patterns(
  elev_range, "Elevational range restriction ", palettes$elev
)

p_hkh_full <- plot_biodiv_patterns(
  HKH_only, "HKH restriction", "Purples"
)

p_uniq_full <- plot_biodiv_patterns(
  uniqueness, "Community uniqueness", palettes$uniq
)

final_plot_full <- (
  (p_total_full | p_small_log_full) /
    (p_elev_full | p_hkh_full) /
    (p_uniq_full | plot_spacer())
) +
  plot_annotation(
    title = "Full HKH region",
    theme = theme(
      plot.title = element_text(
        size = 14,
        face = "bold",
        hjust = 0.5
      )
    )
  )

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

out_fig_dir <- file.path(data_storage_path, "MS_FIG_TABL/Figures")

ggsave(
  filename = file.path(out_fig_dir, "FIG_02_biodiv_patterns.png"),
  plot = final_plot_combined,
  width = 12,
  height = 12,
  dpi = 300
)

