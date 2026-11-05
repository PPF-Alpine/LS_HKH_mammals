library(rnaturalearth)
library(sf)
library(ggplot2)
library(dplyr)

source(here::here("R/00_Config_file.R"))


pa_merge_tr_country <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL_clean.shp")

# Read HKH boundary
hkh_boundary <- st_read(
  "~/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/HKH_boundary/HKH_boundary.shp"
)


#----------------------------------------------------------#
#  spatial layers in same CRS
#----------------------------------------------------------#

hkh_boundary <- hkh_boundary |>
  st_transform(4326) |>
  st_make_valid()

hkh_shape <- st_union(hkh_boundary)

pa_merge_tr_country <- pa_merge_tr_country |>
  st_transform(4326)

world <- rnaturalearth::ne_countries(
  scale = "medium",
  returnclass = "sf"
) |>
  st_transform(4326)

#----------------------------------------------------------#
# Clip background countries to the HKH polygon
#----------------------------------------------------------#

world_hkh <- world |>
  st_geometry() |>
  st_make_valid() |>
  st_intersection(hkh_shape)

# Map limits from the HKH boundary
hkh_extent <- st_bbox(hkh_shape)

#----------------------------------------------------------#
# Prepare protected-area legend categories
#----------------------------------------------------------#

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

#----------------------------------------------------------#
# Map
#----------------------------------------------------------#

map <- ggplot() +
  geom_sf(
    data = world_hkh,
    fill = "grey97",
    colour = "grey70",
    linewidth = 0.2
  ) +
  geom_sf(
    data = pa_plot,
    aes(fill = pa_type),
    colour = NA
  ) +
  # Draw HKH outline last
  geom_sf(
    data = hkh_shape,
    fill = NA,
    colour = "black",
    linewidth = 0.25
  ) +
  scale_fill_manual(
    values = c(
      "Non-border" = "grey40",
      "Border" = "#5FA777"
    ),
    name = "Protected and conserved areas",
    drop = FALSE
  ) +
  coord_sf(
    crs = st_crs(4326),
    xlim = unname(hkh_extent[c("xmin", "xmax")]),
    ylim = unname(hkh_extent[c("ymin", "ymax")]),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    legend.position = "bottom",
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10),
    plot.background = element_rect(
      fill = "white",
      colour = NA
    )
  )

map

#----------------------------------------------------------#
# SAVE FINAL FIGURE
#----------------------------------------------------------#

ggsave(
  filename = file.path(data_storage_path, "MS_FIG_TABL/Figures/Suppl_01_pa_map.png"),
  plot = map,
  width = 10,
  height = 7,
  dpi = 300
)
