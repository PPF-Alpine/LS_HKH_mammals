library(terra)
library(ggplot2)
library(patchwork)

# Load configuration file (packages, functions, data_storage_path)
source(here::here("R/00_Config_file.R"))


# Load rasters

temp_dir <- file.path(data_storage_path, "Datasets", "temp_velocity")
hfi_dir <- file.path(data_storage_path, "Datasets", "hfi")
biodiv_dir <- file.path(data_storage_path, "Output", "biodiv_dimensions")

clim_velocity <- rast(file.path(
  temp_dir, "clim_velocity_temp_capped.tif"
))
climate_tertiles <- rast(file.path(
  temp_dir, "velocity_temp_tertiles.tif"
))

clim_velocity_26 <- rast(file.path(
  temp_dir, "clim_velocity_temp_capped_ssp26.tif"
))
climate_tertiles_26 <- rast(file.path(
  temp_dir, "velocity_temp_tertiles_ssp26.tif"
))

clim_velocity_37 <- rast(file.path(
  temp_dir, "clim_velocity_temp_capped_ssp37.tif"
))
climate_tertiles_37 <- rast(file.path(
  temp_dir, "velocity_temp_tertiles_ssp37.tif"
))

hfi <- rast(file.path(hfi_dir, "hfi_hkh_resample.tif"))
hfi_tertiles <- rast(file.path(hfi_dir, "hfi_hkh_tertiles.tif"))

biodiv <- rast(file.path(
  biodiv_dir, "biodiv_importance_equal_weighted.tif"
))
biodiv_tertiles <- rast(file.path(
  biodiv_dir, "biodiv_importance_tertiles.tif"
))

# Palettes and breaks 

map_palettes <- list(
  biodiversity = c(
    "#FFF0E5", "#D1D1BE", "#8FAFAF", "#477F9B", "#284B83", "#24205C"
  ),
  hfi = c(
    "#DFEBD0", "#A8CDB4", "#69ADA0", "#34888C", "#245F78", "#173B5E"
  ),
  temperature = c(
    "#FFF5B0", "#E8CF45", "#D99A22", "#B96017", "#843313", "#421B19"
  )
)

hfi_breaks <- c(0, 0.01, 0.03, 0.06, 0.10, 0.17, 0.30, Inf)
hfi_labels <- c(
  "0–0.01", ">0.01–0.03", ">0.03–0.06", ">0.06–0.10",
  ">0.10–0.17", ">0.17–0.30", ">0.30"
)

temp_breaks <- c(0, 0.05, 0.1, 0.25, 0.5, 1, 5, Inf)
temp_labels <- c(
  "0–0.05", ">0.05–0.1", ">0.1–0.25", ">0.25–0.5",
  ">0.5–1", ">1–5", ">5"
)

#  one raster map

make_raster_map <- function(r, palette, legend_title, tag,
                            breaks = NULL, band_labels = NULL,
                            tertiles = FALSE) {
  map_data <- as.data.frame(r, xy = TRUE, na.rm = TRUE)
  names(map_data) <- c("x", "y", "value")
  
  if (tertiles) {
    map_data$value <- factor(
      map_data$value,
      levels = 1:3,
      labels = c("Low", "Medium", "High")
    )
  } else if (!is.null(breaks)) {
    map_data$value <- cut(
      map_data$value,
      breaks = breaks,
      labels = band_labels,
      include.lowest = TRUE,
      right = TRUE
    )
  }
  
  if (is.factor(map_data$value)) {
    classes <- levels(map_data$value)
    colours <- grDevices::colorRampPalette(palette)(length(classes))
    
    fill_scale <- scale_fill_manual(
      name = legend_title,
      values = setNames(colours, classes),
      limits = classes,
      drop = FALSE,
      na.value = "transparent",
      na.translate = FALSE
    )
  } else {
    fill_scale <- scale_fill_gradientn(
      name = legend_title,
      colours = palette,
      na.value = "transparent"
    )
  }
  
  ggplot(map_data, aes(x = x, y = y, fill = value)) +
    geom_raster() +
    coord_sf(crs = sf::st_crs(terra::crs(r)), expand = FALSE) +
    fill_scale +
    labs(tag = tag) +
    theme_void() +
    theme(
      legend.position = "inside",
      legend.position.inside = c(0.02, 0.03),
      legend.justification = c(0, 0),
      legend.direction = "vertical",
      legend.title = element_text(size = 12, face = "bold"),
      legend.text = element_text(size = 11),
      legend.key.size = grid::unit(4, "mm"),
      legend.background = element_rect(
        fill = scales::alpha("white", 0.9),
        colour = NA
      ),
      legend.margin = margin(4, 5, 4, 5),
      plot.title = element_text(size = 13, hjust = 0.5),
      plot.tag = element_text(size = 20),
      plot.tag.position = c(0.02, 0.98),
      plot.margin = margin(3, 3, 3, 3))
}

# Biodiversity and human footprint 

p_biodiv_cont <- make_raster_map(
  biodiv, map_palettes$biodiversity, "Biodiversity\ncomposite", "A"
)

p_biodiv <- make_raster_map(
  biodiv_tertiles, map_palettes$biodiversity, "Biodiversity\ncomposite", "B",
  tertiles = TRUE
)

p_hfi_cont <- make_raster_map(
  hfi, map_palettes$hfi, "Human footprint", "C",
  breaks = hfi_breaks,
  band_labels = hfi_labels
)

p_hfi <- make_raster_map(
  hfi_tertiles, map_palettes$hfi, "Human footprint", "D",
  tertiles = TRUE
)

# Temperature velocity scenarios 

make_temp_row <- function(velocity, tertile_raster, scenario, tags) {
  list(
    make_raster_map(
      velocity, map_palettes$temperature, "Temperature\nvelocity", tags[1],
      breaks = temp_breaks,
      band_labels = temp_labels
    ) +
      labs(title = scenario),
    
    make_raster_map(
      tertile_raster, map_palettes$temperature, "Temperature\nvelocity", tags[2],
      tertiles = TRUE
    )
  )
}

temp_original <- make_temp_row(
  clim_velocity, climate_tertiles, "SSP5-8.5", c("E", "F")
)

temp_ssp26 <- make_temp_row(
  clim_velocity_26, climate_tertiles_26, "SSP1-2.6", c("G", "H")
)

temp_ssp37 <- make_temp_row(
  clim_velocity_37, climate_tertiles_37, "SSP3-7.0", c("I", "J")
)

# save maps

combined_maps <- wrap_plots(
  c(
    list(p_biodiv_cont, p_biodiv, p_hfi_cont, p_hfi),
    temp_original,
    temp_ssp26,
    temp_ssp37
  ),
  ncol = 2,
  byrow = TRUE
)

combined_maps

figure_dir <- file.path(data_storage_path, "MS_FIG_TABL", "Figures")

ggsave(
  filename = file.path(figure_dir, "Supp_var_cont_tertiles_all_scen.png"),
  plot = combined_maps,
  width = 14,
  height = 18,
  units = "in",
  dpi = 300)


ggsave(
  filename = file.path(figure_dir, "Supp_var_cont_tertiles_all_scen.jpeg"),
  plot = combined_maps,
  width = 14,
  height = 18,
  units = "in",
  dpi = 300
)


ggsave(
  filename = file.path(figure_dir, "Supp_var_cont_tertiles_all_scen.pdf"),
  plot = combined_maps,
  width = 14,
  height = 18,
  units = "in",
  dpi = 300)


out_fig_dir <- file.path(data_storage_path, "MS_FIG_TABL/Figures/pre_inkscape")
ggsave(
  filename = file.path(out_fig_dir, "Supp_var_cont_tertiles_all_scen.svg"),
  plot = combined_maps,
  width = 14,
  height = 18,
  units = "in",
  dpi = 300
)

