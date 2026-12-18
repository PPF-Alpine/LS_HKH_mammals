# Load configuration file (packages, functions, data_storage_path)
source(here::here("R/00_Config_file.R"))

# read shps
hkh_gmba <- sf::st_read(file.path(data_storage_path, "Datasets/HKH_boundary/HKH_GMBA_clip.shp"))

hkh_gmba_mountains <- c("Himalaya",
                        "Hindu Kush",
                        "Balochistan Ranges",
                        "Karakoram",
                        "Tibetan Plateau")

hkh_gmba_subset <- hkh_gmba|>
  filter(MapName%in%hkh_gmba_mountains)

hkh_boundaries <- sf::st_read(file.path(data_storage_path, "Datasets/HKH_boundary/HKH_Boundary.shp"))


library(sf)
library(dplyr)
library(ggplot2)

# Project both layers to a Lambert conformal conic projection centred on the HKH.
hkh_map_crs <- st_crs(
  "+proj=lcc +lat_1=25 +lat_2=40 +lat_0=32 +lon_0=85 +datum=WGS84 +units=m +no_defs"
)

hkh_outline <- hkh_boundaries |>
  st_transform(hkh_map_crs) |>
  st_make_valid() |>
  summarise()

# Dissolve polygon pieces so each GMBA region gets one label.
gmba_regions <- hkh_gmba_subset |>
  st_transform(hkh_map_crs) |>
  st_make_valid() |>
  group_by(MapName) |>
  summarise(.groups = "drop")

gmba_labels <- gmba_regions |>
  mutate(
    map_label = if_else(
      MapName == "Balochistan Ranges",
      "Balochistan\nRanges",
      MapName
    )
  ) |>
  st_point_on_surface()

region_colours <- c(
  "Himalaya"           = "#E8BC87",
  "Hindu Kush"         = "#98B9A4",
  "Balochistan Ranges" = "#D5A4A0",
  "Karakoram"          = "#B7A8CC",
  "Tibetan Plateau"    = "#A9C5D8"
)

world <- rnaturalearth::ne_countries(scale = 50, returnclass = "sf")

# Use the bounding box in the same projected CRS as the map.
hkh_bbox <- sf::st_bbox(hkh_outline)

map <- ggplot() +
  geom_sf(
    data = world,
    fill = "grey96",
    colour = "grey75",
    linewidth = 0.2
  ) +
  geom_sf(
    data = hkh_outline,
    fill = "grey88",
    colour = NA
  ) +
  geom_sf(
    data = gmba_regions,
    aes(fill = MapName),
    colour = "grey40",
    linewidth = 0.2,
    alpha=0.8
  ) +
  geom_sf(
    data = hkh_outline,
    fill = NA,
    colour = "grey30",
    linewidth = 0.2
  ) +
  geom_sf_text(
    data = gmba_labels,
    aes(label = map_label),
    size = 4,
    lineheight = 0.9
  ) +
  scale_fill_manual(values = region_colours, guide = "none") +
  coord_sf(
    crs = sf::st_crs(hkh_outline),
    xlim = unname(hkh_bbox[c("xmin", "xmax")]),
    ylim = unname(hkh_bbox[c("ymin", "ymax")]),
    datum = NA,
    expand = FALSE
  ) +
  theme_void()

map


out_fig_dir <- file.path(data_storage_path, "MS_FIG_TABL/Figures/pre_inkscape")

ggsave(
  filename = file.path(out_fig_dir, "SUPPL_HKH_GMBA_regions.svg"),
  plot = map,
  width = 180,
  height = 95,
  units = "mm"
)
