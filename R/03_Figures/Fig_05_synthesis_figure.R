#----------------------------------------------------------#
# SYNTHESIS FIGURE
#----------------------------------------------------------#

library(terra)
library(sf)
library(dplyr)
library(tidyr)
library(readxl)
library(ggplot2)
library(ggbeeswarm)
library(patchwork)
#install.packages("ggnewscale")
library(ggnewscale)

source(here::here("R/00_Config_file.R"))

#----------------------------------------------------------#
# Load tertile rasters
#----------------------------------------------------------#

# species list
species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list",
    "species_list_HKH_mammals_ANALYSES.xlsx"))

# contains species numbers n_species per border segment seg_id
species_list_transb <- read.csv(
  file.path(
    data_storage_path,
    "Datasets/species_list/species_metadata",
    "segment_summary.csv"))

# Read HKH boundary
hkh_shape <- st_read(
  "~/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/HKH_boundary/HKH_boundary.shp")


# load border tertile rasters 
border_tertiles <- rast(
  file.path(
    data_storage_path,
    "Output/synthesis/border_tertiles_map_buffer.tif"))

pa_merge_tr_country <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL_clean.shp")

pa_plot <- pa_merge_tr_country |>
  mutate(
    pa_type = factor(
      transb,
      levels = c("no", "yes"),
      labels = c(
        "Non-border",
        "Border"
      )
    )
  ) |>
  filter(!is.na(pa_type)) |>
  # Draw green areas last so they remain visible
  arrange(pa_type)


# seg_id --> link with transb species
border_segments <- st_read(
  file.path(
    data_storage_path,
    "Datasets/GADM/segment_buffers_10_GADM.shp"))

# Join transboundary mammal richness to the original border lines
border_segments_richness <- border_segments |>
  dplyr::mutate(seg_id = as.character(seg_id)) |>
  dplyr::left_join(
    species_list_transb |>
      dplyr::transmute(seg_id = as.character(seg_id), n_species),
    by = "seg_id"
  )

# Check which segments have no matching richness value
border_segments_richness |>
  sf::st_drop_geometry() |>
  dplyr::filter(is.na(n_species)) |>
  dplyr::select(seg_id)

#-------------------------------------------------------------------------------#
# select only where biodiversity == 3 and remake bivariate plot for border regions
#------------------------------------------------------------------------------#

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
  border_tertiles,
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
# Panel A Prio areas and protected not protected
#----------------------------------------------------------#
p_map <- ggplot() +
  geom_sf(
    data = pa_plot,
    aes(fill = pa_type),
    colour = NA,
    alpha = 0.35
  ) +
  scale_fill_manual(
    values = c(
      "Non-border" = "#C9A77D",
      "Border" = "#8C5638"
    ),
    guide = "none"
  ) +
  ggnewscale::new_scale_fill() +
  geom_raster(
    data = map_df,
    aes(x = x, y = y, fill = map_class, alpha = opacity)
  ) +
  scale_alpha_identity() +
  scale_fill_manual(
    values = map_colours,
    breaks = c("bio_low", "bio_medium"),
    labels = c("Low", "Medium"),
    name = "Biodiversity importance",
    guide = guide_legend(
      override.aes = list(alpha = grey_alpha)
    )
  ) +
  geom_sf(
    data = hkh_shape,
    fill = NA,
    colour = "black",
    linewidth = 0.25
  ) +
  coord_sf(
    crs = sf::st_crs(terra::crs(border_tertiles)),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    panel.background = element_rect(fill = "white", colour = NA),
    plot.background = element_rect(fill = "white", colour = NA),
    legend.position = "bottom",
    legend.text = element_text(size = 10)
  )

plot(p_map)
