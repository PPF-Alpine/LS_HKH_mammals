library(terra)
library(sf)
library(dplyr)
library(units)
library(ggplot2)
library(patchwork)

#----------------------------------------------------------#
# load rasters 
#----------------------------------------------------------#

biodiv_tertiles <- rast(
  file.path(
    data_storage_path,
    "Output/biodiv_dimensions/biodiv_importance_tertiles.tif"
  )
)

hfi_tertiles <- rast(
  file.path(
    data_storage_path,
    "Datasets/hfi/hfi_hkh_tertiles.tif"
  )
)

climate_tertiles <- rast(
  file.path(
    data_storage_path,
    "Datasets/temp_velocity/velocity_temp_tertiles.tif"
  )
)


border_segments <- sf::st_read(
  file.path(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp")
)

border_segments <- sf::st_transform(border_segments, crs(climate_tertiles))


#----------------------------------------------------------#
# resample 
#----------------------------------------------------------#


layers <- c(
  biodiv_tertiles,
  hfi_tertiles,
  climate_tertiles
)

names(layers) <- c(
  "biodiversity",
  "hfi",
  "clim_velocity"
)

#----------------------------------------------------------#
# plot settings  
#----------------------------------------------------------#


bivar_cols <- c(
  "11" = "#e8e8e8",
  "12" = "#b8d6be",
  "13" = "#73ae80",
  "21" = "#dfb0d6",
  "22" = "#a5add3",
  "23" = "#5698b9",
  "31" = "#be64ac",
  "32" = "#8c62aa",
  "33" = "#3b4994"
)


#----------------------------------------------------------#
# make full region map 
#----------------------------------------------------------#

p_full_bio_clim <- make_full_region_map(
  biodiv_tertiles,
  climate_tertiles,
  border_segments
)

p_full_bio_hfi <- make_full_region_map(
  biodiv_tertiles,
  hfi_tertiles,
  border_segments
)

p_full_clim_hfi <- make_full_region_map(
  climate_tertiles,
  hfi_tertiles,
  border_segments
)

#----------------------------------------------------------#
# combine  
#----------------------------------------------------------#

# legends 
legend_clim_hfi <- make_bivar_legend(
  xlab = "Human footprint",
  ylab = "Temperature velocity")

legend_bio_clim <- make_bivar_legend(
  xlab = "Temperature velocity",
  ylab = "Biodiversity")

legend_bio_hfi <- make_bivar_legend(
  xlab = "Human footprint",
  ylab = "Biodiversity")


#----------------------------------------------------------#
# ADD PANEL LABELS TO BIVARIATE MAPS
#----------------------------------------------------------#

p_full_bio_clim <- p_full_bio_clim +
  labs(tag = "A") +
  theme(
    plot.tag = element_text(
      size = 20
    ),
    plot.tag.position = c(0.02, 0.98)
  )

p_full_bio_hfi <- p_full_bio_hfi +
  labs(tag = "B") +
  theme(
    plot.tag = element_text(
      size = 20
    ),
    plot.tag.position = c(0.02, 0.98)
  )

p_full_clim_hfi <- p_full_clim_hfi +
  labs(tag = "C") +
  theme(
    plot.tag = element_text(
      size = 20
    ),
    plot.tag.position = c(0.02, 0.98)
  )


#----------------------------------------------------------#
# PUT LEGEND UNDER EACH BIVARIATE MAP
#----------------------------------------------------------#

map_margin <- theme(plot.margin = margin(2, 0, 2, 0))

legend_theme <- theme(
  axis.title = element_text(size = 9),
  axis.text = element_text(size = 8),
  plot.margin = margin(2, 2, 2, 4)
)

combined_all <- patchwork::wrap_plots(
  A = p_full_bio_clim + map_margin,
  B = legend_bio_clim + legend_theme,
  C = p_full_bio_hfi + map_margin,
  D = legend_bio_hfi + legend_theme,
  E = p_full_clim_hfi + map_margin,
  F = legend_clim_hfi + legend_theme,
  design = "
AB
CD
EF
",
  widths = c(1, 0.22)
)

combined_all

ggsave(
  filename = file.path(
    data_storage_path,
    "MS_FIG_TABL/Figures/Supp_bivariates.png"
  ),
  plot = combined_all,
  width = 10,
  height = 13,
  units = "in",
  dpi = 300
)




