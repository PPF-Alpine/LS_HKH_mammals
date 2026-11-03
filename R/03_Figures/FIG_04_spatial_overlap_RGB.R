#----------------------------------------------------------#
# load rasters 
#----------------------------------------------------------#

biodiv_class <- rast(
  file.path(
    data_storage_path,
    "Output/biodiv_dimensions/biodiv_importance_tertiles.tif"
  )
)

hfi_class <- rast(
  file.path(
    data_storage_path,
    "Datasets/hfi/hfi_hkh_tertiles.tif"
  )
)

climate_class <- rast(
  file.path(
    data_storage_path,
    "Datasets/temp_velocity/velocity_temp_tertiles.tif"
  )
)

#----------------------------------------------------------#
# combine 
#----------------------------------------------------------#



rgb_layers <- c(
  biodiv_class,
  hfi_class,
  climate_class
)

names(rgb_layers) <- c(
  "biodiversity",
  "hfi",
  "temperature_velocity"
)

#----------------------------------------------------------#
# Convert to a dataframe and assign RGB colours
#----------------------------------------------------------#

rgb_df <- as.data.frame(
  rgb_layers,
  xy = TRUE,
  na.rm = TRUE
)

# Convert classes 1, 2, 3 to channel intensities 0, 0.5, 1
rgb_df <- rgb_df |>
  mutate(
    colour = rgb(
      red   = (biodiversity - 1) / 2,
      green = (hfi - 1) / 2,
      blue  = (temperature_velocity - 1) / 2
    )
  )

#----------------------------------------------------------#
# Plot RGB map
#----------------------------------------------------------#

p_rgb <- ggplot() +
  geom_raster(
    data = rgb_df,
    aes(x = x, y = y, fill = colour)
  ) +
  scale_fill_identity() +
  coord_sf(
    crs = terra::crs(biodiv_class),
    expand = FALSE
  ) +
  labs(
    title = "Biodiversity importance, human footprint and temperature velocity",
    subtitle = paste(
      "Red = biodiversity importance",
      "| Green = human footprint",
      "| Blue = temperature velocity"
    )
  ) +
  theme_void() +
  theme(
    panel.background = element_rect(
      fill = "grey85",
      colour = NA
    ),
    plot.title = element_text(size = 12),
    plot.subtitle = element_text(size = 9)
  )

p_rgb








###############
#----------------------------------------------------------#
# Colours: original RGB, with black and white swapped
#----------------------------------------------------------#

combo_colour <- function(biodiversity, hfi, temperature_velocity) {
  
  colours <- rgb(
    red   = (biodiversity - 1) / 2,
    green = (hfi - 1) / 2,
    blue  = (temperature_velocity - 1) / 2
  )
  
  all_low <- biodiversity == 1 &
    hfi == 1 &
    temperature_velocity == 1
  
  all_high <- biodiversity == 3 &
    hfi == 3 &
    temperature_velocity == 3
  
  colours[all_low]  <- "#FFFFFF"
  colours[all_high] <- "#000000"
  
  colours
}

rgb_df <- rgb_df |>
  mutate(
    colour = combo_colour(
      biodiversity,
      hfi,
      temperature_velocity
    )
  )

#----------------------------------------------------------#
# Map
#----------------------------------------------------------#

p_rgb <- ggplot(rgb_df) +
  geom_raster(
    aes(x = x, y = y, fill = colour)
  ) +
  scale_fill_identity() +
  coord_sf(
    crs = terra::crs(biodiv_class),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    panel.background = element_rect(
      fill = "transparent",
      colour = NA
    ),
    plot.title = element_text(size = 12),
    plot.subtitle = element_text(size = 9)
  )

#----------------------------------------------------------#
# Circular colour-mixing guide
#----------------------------------------------------------#

wheel_df <- expand.grid(
  x = seq(-1, 1, length.out = 400),
  y = seq(-1, 1, length.out = 400)
) |>
  mutate(
    radius = sqrt(x^2 + y^2),
    
    # Red at the top, green bottom-left, blue bottom-right
    hue = ((atan2(y, x) - pi / 2) / (2 * pi)) %% 1
  ) |>
  filter(radius >= 0.55, radius <= 1) |>
  mutate(
    colour = hsv(h = hue, s = 1, v = 1)
  )

p_wheel <- ggplot(wheel_df, aes(x, y)) +
  geom_raster(aes(fill = colour)) +
  scale_fill_identity() +
  
  annotate(
    "text",
    x = 0, y = 1.22,
    label = "Biodiversity importance",
    colour = "#C00000",
    fontface = "bold",
    size = 4
  ) +
  annotate(
    "text",
    x = -1.05, y = -0.75,
    label = "Human\nfootprint",
    colour = "#008000",
    fontface = "bold",
    size = 4
  ) +
  annotate(
    "text",
    x = 1.05, y = -0.75,
    label = "Temperature\nvelocity",
    colour = "#0000CC",
    fontface = "bold",
    size = 4
  ) +
  annotate(
    "text",
    x = 0, y = 0,
    label = "Colour\nmixing",
    size = 3.5
  ) +
  
  # Explicit keys for overridden colours
  annotate(
    "point",
    x = -0.65, y = -1.35,
    shape = 22, size = 5,
    fill = "white", colour = "grey40"
  ) +
  annotate(
    "text",
    x = -0.48, y = -1.35,
    label = "All three low",
    hjust = 0, size = 3.5
  ) +
  annotate(
    "point",
    x = -0.65, y = -1.65,
    shape = 22, size = 5,
    fill = "black", colour = "black"
  ) +
  annotate(
    "text",
    x = -0.48, y = -1.65,
    label = "All three high",
    hjust = 0, size = 3.5
  ) +
  coord_fixed(
    xlim = c(-1.65, 1.65),
    ylim = c(-1.85, 1.45),
    expand = FALSE
  ) +
  theme_void()

#----------------------------------------------------------#
# FINAL map together
#----------------------------------------------------------#
# Map with circular guide on the right
p_final <- (p_rgb | p_wheel) +
  patchwork::plot_layout(widths = c(4, 1.4))

p_final

#----------------------------------------------------------#
# Biodiversity, HF and temperature velocity separately
#----------------------------------------------------------#

make_tertile_map <- function(r, title, colours) {
  
  plot_df <- as.data.frame(r, xy = TRUE, na.rm = TRUE)
  names(plot_df) <- c("x", "y", "class")
  
  plot_df$class <- factor(
    plot_df$class,
    levels = c(1, 2, 3),
    labels = c("Low", "Medium", "High")
  )
  
  ggplot(plot_df, aes(x = x, y = y, fill = class)) +
    geom_raster() +
    scale_fill_manual(
      values = setNames(colours, c("Low", "Medium", "High")),
      drop = FALSE,
      name = title
    ) +
    coord_sf(
      crs = terra::crs(r),
      expand = FALSE
    ) +
    labs(title = title) +
    theme_void() +
    theme(
      plot.title = element_text(size = 12, face = "bold"),
      legend.position = "right",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 10)
    )
}

grey_shades <- c("#E0E0E0", "#969696", "#252525")

p_biodiv <- make_tertile_map(
  biodiv_class,
  title = "Biodiversity importance",
  colours = grey_shades
)

p_hfi <- make_tertile_map(
  hfi_class,
  title = "Human footprint",
  colours = grey_shades
)

p_temp <- make_tertile_map(
  climate_class,
  title = "Temperature velocity",
  colours = grey_shades
)

p_separate <- (p_biodiv | p_hfi | p_temp)


p_separate

#----------------------------------------------------------#
# Save as SVG
#----------------------------------------------------------#

output_dir <- file.path(
  data_storage_path,
  "MS_FIG_TABL/Figures/pre_inkscape"
)

plots_to_save <- list(
  biodiversity_tertiles = p_biodiv,
  human_footprint_tertiles = p_hfi,
  temperature_velocity_tertiles = p_temp
)

for (plot_name in names(plots_to_save)) {
  ggsave(
    filename = file.path(output_dir, paste0(plot_name, ".svg")),
    plot = plots_to_save[[plot_name]],
    device = svglite::svglite,
    width = 9,
    height = 5,
    units = "in",
    bg = "white"
  )
}

ggsave(
  filename = file.path(output_dir, "FIG_04_tertile_maps.svg"),
  plot = p_separate,
  device = svglite::svglite,
  width = 18,
  height = 5,
  units = "in",
  bg = "white"
)


ggsave(
  filename = file.path(output_dir, "FIG_04_RGB_overlap_map.svg"),
  plot = p_final,
  device = svglite::svglite,
  width = 18,
  height = 5,
  units = "in"
)

