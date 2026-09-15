library(terra)
library(sf)
library(dplyr)
library(units)
library(ggplot2)
library(patchwork)

#----------------------------------------------------------#
# load rasters 
#----------------------------------------------------------#

biodiv_imp <- rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_equal_weighted.tif")
)

clim_velocity_temp <- rast(
  file.path(data_storage_path, "Datasets/climate_shift/clim_velocity/clim_velocity_temp_capped.tif")
)

hfi <- rast(
  file.path(data_storage_path, "Datasets/hfi/hfi_hkh.tif")
)

border_segments <- sf::st_read(
  file.path(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp")
)

border_segments <- sf::st_transform(border_segments, crs(clim_velocity_temp))

buffer_stats <- readxl::read_xlsx(paste0(data_storage_path,"Output/priority_indices/dataframes/buffer_stats_border.xlsx"))|>
  rename(seg_id=ID)

#----------------------------------------------------------#
# resample 
#----------------------------------------------------------#
template <- clim_velocity_temp

biodiv_rs <- crop(biodiv_imp, template)
biodiv_rs <- resample(biodiv_rs, template, method = "bilinear")

hfi_rs <- crop(hfi, template)
hfi_rs <- resample(hfi_rs, template, method = "bilinear")

template[!is.na(template)] <- 1

hfi_rs[is.na(hfi_rs)] <- 0
hfi_rs <- mask(hfi_rs, template)

layers <- c(
  biodiv_rs,
  hfi_rs,
  clim_velocity_temp
)

names(layers) <- c(
  "biodiversity",
  "hfi",
  "clim_velocity"
)

#----------------------------------------------------------#
# plot settings  
#----------------------------------------------------------#

# for the border region map 
stat_to_plot <- "median"   # options: "mean", "median", "q90"
buffer_dist  <- 100000     # metres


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
# classify into low medium and high 
#----------------------------------------------------------#
biodiv_class  <- classify_raster_3(biodiv_rs)
climate_class <- classify_raster_3(clim_velocity_temp)
hfi_class     <- classify_raster_3(hfi_rs)

#----------------------------------------------------------#
# make full region map 
#----------------------------------------------------------#

p_full_bio_clim <- make_full_region_map(
  biodiv_class,
  climate_class,
  border_segments
)

p_full_bio_hfi <- make_full_region_map(
  biodiv_class,
  hfi_class,
  border_segments
)

p_full_clim_hfi <- make_full_region_map(
  climate_class,
  hfi_class,
  border_segments
)

#----------------------------------------------------------#
# biodiversity importance seperately
#----------------------------------------------------------#

bio_df <- as.data.frame(
  biodiv_class,
  xy = TRUE,
  na.rm = TRUE
)

names(bio_df) <- c("x", "y", "biodiversity")

# convert classes to labelled factor
bio_df <- bio_df |>
  mutate(
    biodiversity = factor(
      biodiversity,
      levels = c(1, 2, 3),
      labels = c("Low", "Medium", "High")
    )
  )


p_biodiv <- ggplot() +
  geom_raster(
    data = bio_df,
    aes(
      x = x,
      y = y,
      fill = biodiversity
    )
  ) +
  geom_sf(
    data = border_segments,
    inherit.aes = FALSE,
    colour = "grey30",
    linewidth = 0.25
  ) +
  coord_sf(
    crs = terra::crs(biodiv_class),
    expand = FALSE
  ) +
  scale_fill_manual(
    values = c(
      "Low"    = "#e8e8e8",
      "Medium" = "#8c96c6",
      "High"   = "#88419d"
    ),
    name = "Biodiversity\nimportance"
  ) +
  labs(tag = "A") +
  theme_void() +
  theme(
    legend.position = "right",
    plot.tag = element_text(
      size = 20,
      face = "bold"
    ),
    plot.tag.position = c(0.02, 0.98)
  )

p_biodiv

#----------------------------------------------------------#
# combine both 
#----------------------------------------------------------#

# biodiversity importance top
# bivariate maps bottom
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
  labs(tag = "B") +
  theme(
    plot.tag = element_text(
      size = 20,
      face = "bold"
    ),
    plot.tag.position = c(0.02, 0.98)
  )

p_full_bio_hfi <- p_full_bio_hfi +
  labs(tag = "C") +
  theme(
    plot.tag = element_text(
      size = 20,
      face = "bold"
    ),
    plot.tag.position = c(0.02, 0.98)
  )

p_full_clim_hfi <- p_full_clim_hfi +
  labs(tag = "D") +
  theme(
    plot.tag = element_text(
      size = 20,
      face = "bold"
    ),
    plot.tag.position = c(0.02, 0.98)
  )


#----------------------------------------------------------#
# PUT LEGEND UNDER EACH BIVARIATE MAP
#----------------------------------------------------------#
p_biodiv <- p_biodiv +
  theme(
    plot.margin = margin(0, 0, 0, 0)
  )

p_full_bio_clim <- p_full_bio_clim +
  theme(plot.margin = margin(0, 0, 0, 0))

p_full_bio_hfi <- p_full_bio_hfi +
  theme(plot.margin = margin(0, 0, 0, 0))

p_full_clim_hfi <- p_full_clim_hfi +
  theme(plot.margin = margin(0, 0, 0, 0))

# panels

panel_bio_clim <-
  p_full_bio_clim /
  legend_bio_clim +
  plot_layout(
    heights = c(1, 0.28)
  )

panel_bio_hfi <-
  p_full_bio_hfi /
  legend_bio_hfi +
  plot_layout(
    heights = c(1, 0.28)
  )

panel_clim_hfi <-
  p_full_clim_hfi /
  legend_clim_hfi +
  plot_layout(
    heights = c(1, 0.28)
  )


#----------------------------------------------------------#
# SECOND ROW: THREE BIVARIATE MAPS
#----------------------------------------------------------#

bottom_row <-
  panel_bio_clim |
  panel_bio_hfi |
  panel_clim_hfi


#----------------------------------------------------------#
# FINAL FIGURE
# biodiversity importance large on top,
# three bivariate maps below
#----------------------------------------------------------#

combined_all <-
  p_biodiv /
  bottom_row +
  plot_layout(
    heights = c(0.8, 1.6)
  )

x11()
combined_all

#----------------------------------------------------------#
# SAVE FINAL FIGURE
#----------------------------------------------------------#

ggsave(
  filename = file.path(data_storage_path, "Output/priority_indices/biodiv_imp_bivariat_2.jpeg"),
  plot = combined_all,
  width = 14,
  height = 8,
  dpi = 300
)

ggsave(
  filename = file.path(data_storage_path, "Output/priority_indices/biodiv_imp_bivariat_2.svg"),
  plot = combined_all,
  width = 12,
  height = 12,
  dpi = 300
)


###########################TEST##################################
# Make maps and legends more compact
p_biodiv <- p_biodiv +
  theme(plot.margin = margin(0, 0, -5, 0))

p_full_bio_clim <- p_full_bio_clim +
  theme(plot.margin = margin(0, 0, -8, 0))

p_full_bio_hfi <- p_full_bio_hfi +
  theme(plot.margin = margin(0, 0, -8, 0))

p_full_clim_hfi <- p_full_clim_hfi +
  theme(plot.margin = margin(0, 0, -8, 0))

# Slightly larger bivariate legends
legend_bio_clim <- legend_bio_clim +
  theme(
    plot.margin = margin(-8, 10, 0, 10),
    axis.title = element_text(size = 9),
    axis.text = element_text(size = 8)
  )

legend_bio_hfi <- legend_bio_hfi +
  theme(
    plot.margin = margin(-8, 10, 0, 10),
    axis.title = element_text(size = 9),
    axis.text = element_text(size = 8)
  )

legend_clim_hfi <- legend_clim_hfi +
  theme(
    plot.margin = margin(-8, 10, 0, 10),
    axis.title = element_text(size = 9),
    axis.text = element_text(size = 8)
  )

# Give the legends slightly more space
panel_bio_clim <- p_full_bio_clim / legend_bio_clim +
  plot_layout(heights = c(1, 0.23))

panel_bio_hfi <- p_full_bio_hfi / legend_bio_hfi +
  plot_layout(heights = c(1, 0.23))

panel_clim_hfi <- p_full_clim_hfi / legend_clim_hfi +
  plot_layout(heights = c(1, 0.23))

bottom_row <- panel_bio_clim | panel_bio_hfi | panel_clim_hfi

combined_all <- p_biodiv / bottom_row +
  plot_layout(heights = c(0.80, 1.10))

x11(width = 14, height = 8)
combined_all


ggsave(
  filename = file.path(data_storage_path, "Output/priority_indices/biodiv_imp_bivariat_2.jpeg"),
  plot = combined_all,
  width = 14,
  height = 8,
  dpi = 300
)

