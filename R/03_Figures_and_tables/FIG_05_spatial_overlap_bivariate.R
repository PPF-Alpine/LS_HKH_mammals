library(terra)
library(sf)
library(dplyr)
library(ggplot2)
library(patchwork)

source(here::here("R/00_Config_file.R"))
#----------------------------------------------------------#
# Load tertile rasters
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

# Read HKH boundary
hkh_shape <- st_read(
  "~/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/HKH_boundary/HKH_boundary.shp"
)



# Check alignment before combining
compareGeom(
  biodiv_tertiles,
  hfi_tertiles,
  climate_tertiles,
  stopOnError = TRUE
)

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
# BIVARIATE WITH BIODIV in GREY
#----------------------------------------------------------#
#----------------------------------------------------------#
# Prepare map data
#----------------------------------------------------------#
bivar_cols <- c(
  "11" = "#FAF2DE",
  "12" = "#b8d6be",
  "13" = "#73ae80",
  "21" = "#dfb0d6",
  "22" = "#a5add3",
  "23" = "#5698b9",
  "31" = "#be64ac",
  "32" = "#8c62aa",
  "33" = "#3b4994"
)
grey_alpha <- 0.2

map_df <- as.data.frame(
  layers,
  xy = TRUE,
  na.rm = TRUE
) |>
  mutate(
    map_class = case_when(
      biodiversity == 1 ~ "bio_low",
      biodiversity == 2 ~ "bio_medium",
      biodiversity == 3 ~ paste0(clim_velocity, hfi)
    ),
    opacity = if_else(biodiversity == 3, 1, grey_alpha)
  )

map_colours <- c(
  bivar_cols,
  "bio_low" = "white",
  "bio_medium" = "grey10"
)

#----------------------------------------------------------#
# Map
#----------------------------------------------------------#

p_map <- ggplot(map_df) +
  geom_raster(
    aes(
      x = x,
      y = y,
      fill = map_class,
      alpha = opacity
    )
  ) +
  geom_sf(
    data = hkh_shape,
    fill = NA,
    colour = "black",
    linewidth = 0.25
  ) +
  scale_alpha_identity() +
  scale_fill_manual(
    values = map_colours,
    breaks = c("bio_low", "bio_medium"),
    labels = c("Low", "Medium"),
    name = NULL
  ) +
  coord_sf(
    crs = terra::crs(biodiv_tertiles),
    expand = FALSE
  ) +
  guides(
    fill = guide_legend(
      override.aes = list(alpha = grey_alpha)
    )
  ) +
  theme_void() +
  theme(
    panel.background = element_rect(
      fill = "white",
      colour = NA
    ),
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 10),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.text = element_text(size = 10)
  )
#----------------------------------------------------------#
# Bivariate colour legend
#----------------------------------------------------------#

legend_df <- expand.grid(
  hfi = 1:3,
  clim_velocity = 1:3
) |>
  mutate(
    combination = paste0(clim_velocity, hfi)
  )

p_bivar_legend <- ggplot(
  legend_df,
  aes(x = hfi, y = clim_velocity, fill = combination)
) +
  geom_tile(
    colour = "white",
    linewidth = 0.4
  ) +
  scale_fill_manual(
    values = bivar_cols,
    guide = "none"
  ) +
  scale_x_continuous(
    breaks = 1:3,
    labels = c("Low", "Medium", "High"),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    breaks = 1:3,
    labels = c("Low", "Medium", "High"),
    expand = c(0, 0)
  ) +
  coord_fixed() +
  labs(
    x = "Human footprint",
    y = "Temperature velocity"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    panel.grid = element_blank(),
    axis.title.x = element_text(
      size = 11,
      margin = margin(t = 8)
    ),
    axis.title.y = element_text(
      size = 11,
      angle = 90,
      margin = margin(r = 8)
    ),
    axis.text = element_text(colour = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )

#----------------------------------------------------------#
# Combine with bivariate legend
#----------------------------------------------------------#

p_bivar_legend <- p_bivar_legend +
  labs(title = NULL) +
  theme(
    plot.title = element_blank()
  )

combined_map_grey <- (p_map | p_bivar_legend) +
  plot_layout(widths = c(5, 1.2))

combined_map_grey

#----------------------------------------------------------#
# Save
#----------------------------------------------------------#

output_dir <- file.path(
  data_storage_path,
  "MS_FIG_TABL/Figures/pre_inkscape"
)

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = file.path(
    output_dir,
    "FIG_04_temp_hfi_biodiv_grey.png"
  ),
  plot = combined_map_grey,
  width = 13,
  height = 7,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = file.path(
    output_dir,
    "FIG_04_temp_hfi_biodiv_grey.svg"
  ),
  plot = combined_map_grey,
  device = svglite::svglite,
  width = 13,
  height = 7,
  bg = "white"
)


#----------------------------------------------------------#
# BIVARIATE WITH OPACITY
#----------------------------------------------------------#
#----------------------------------------------------------#
# Colours and opacity
#----------------------------------------------------------#
# First digit = temperature velocity
# Second digit = human footprint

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

# Adjust this to control how faded the other areas appear
outside_alpha <- 0.40

#----------------------------------------------------------#
# Prepare map data
#----------------------------------------------------------#

map_df <- as.data.frame(
  layers,
  xy = TRUE,
  na.rm = TRUE
) |>
  mutate(
    combination = paste0(clim_velocity, hfi),
    biodiv_group = factor(
      if_else(
        biodiversity == 3,
        "High",
        "Low or medium"
      ),
      levels = c("High", "Low or medium")
    )
  )

#----------------------------------------------------------#
# One bivariate map, highlighting high biodiversity areas
#----------------------------------------------------------#

p_map <- ggplot(map_df) +
  geom_raster(
    aes(
      x = x,
      y = y,
      fill = combination,
      alpha = biodiv_group
    )
  ) +
  scale_fill_manual(
    values = bivar_cols,
    guide = "none"
  ) +
  scale_alpha_manual(
    values = c(
      "High" = 1,
      "Low or medium" = outside_alpha
    ),
    name = "Biodiversity importance",
    drop = FALSE
  ) +
  guides(
    alpha = guide_legend(
      override.aes = list(fill = "#3b4994")
    )
  ) +
  coord_sf(
    crs = terra::crs(biodiv_tertiles),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    # White background ensures faded colours remain pale
    panel.background = element_rect(
      fill = "white",
      colour = NA
    ),
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    plot.title = element_text(size = 14, face = "bold"),
    plot.subtitle = element_text(size = 11),
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 10)
  )

#----------------------------------------------------------#
# Bivariate colour legend
#----------------------------------------------------------#

legend_df <- expand.grid(
  hfi = 1:3,
  clim_velocity = 1:3
) |>
  mutate(
    combination = paste0(clim_velocity, hfi)
  )

p_bivar_legend <- ggplot(
  legend_df,
  aes(x = hfi, y = clim_velocity, fill = combination)
) +
  geom_tile(
    colour = "white",
    linewidth = 0.4
  ) +
  scale_fill_manual(
    values = bivar_cols,
    guide = "none"
  ) +
  scale_x_continuous(
    breaks = 1:3,
    labels = c("Low", "Medium", "High"),
    expand = c(0, 0)
  ) +
  scale_y_continuous(
    breaks = 1:3,
    labels = c("Low", "Medium", "High"),
    expand = c(0, 0)
  ) +
  coord_fixed() +
  labs(
    x = "Human footprint",
    y = "Temperature velocity"
  ) +
  theme_minimal(base_size = 10) +
  theme(
    panel.grid = element_blank(),
    axis.title.x = element_text(
      size = 11,
      margin = margin(t = 8)
    ),
    axis.title.y = element_text(
      size = 11,
      angle = 90,
      margin = margin(r = 8)
    ),
    axis.text = element_text(colour = "black"),
    plot.margin = margin(15, 15, 15, 15)
  )

#----------------------------------------------------------#
# Combine map and legend
#----------------------------------------------------------#

combined_map <- (p_map | p_bivar_legend) +
  plot_layout(widths = c(5, 1.2))

combined_map

#----------------------------------------------------------#
# Save
#----------------------------------------------------------#

output_dir <- file.path(
  data_storage_path,
  "MS_FIG_TABL/Figures"
)

dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

ggsave(
  filename = file.path(
    output_dir,
    "FIG_04_temp_hfi_high_biodiv.png"
  ),
  plot = combined_map,
  width = 13,
  height = 7,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = file.path(
    output_dir,
    "FIG_04_temp_hfi_high_biodiv.svg"
  ),
  plot = combined_map,
  device = svglite::svglite,
  width = 13,
  height = 7,
  bg = "white"
)

################################

