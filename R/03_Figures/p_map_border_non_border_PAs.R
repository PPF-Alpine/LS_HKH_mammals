library(rnaturalearth)

pa_merge_tr_country <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL.shp")

# Read HKH boundary
hkh_boundary <- st_read(
  "~/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/HKH_boundary/HKH_boundary.shp"
)

world <- rnaturalearth::ne_countries(
  scale = "medium",
  returnclass = "sf"
)

map<-ggplot() +
  geom_sf(
    data = world,
    fill = "grey97",
    colour = "grey70",
    linewidth = 0.2
  ) +
  geom_sf(
    data = hkh_boundary,
    colour = "black",
    linewidth = 0.2
  ) +
  geom_sf(
    data = pa_merge_tr_country |> filter(transb == "no"),
    fill = "grey40",
    colour = NA
  ) +
  geom_sf(
    data = pa_merge_tr_country |> filter(transb == "yes"),
    fill = "#5FA777",
    linewidth = 0.2
  ) +
  coord_sf(
    xlim = c(60, 110),
    ylim = c(15, 45),
    expand = FALSE
  ) +
  theme_void()

#----------------------------------------------------------#
# SAVE FINAL FIGURE
#----------------------------------------------------------#

ggsave(
  filename = file.path(data_storage_path, "Output/pa/pa_map.jpeg"),
  plot = map,
  width = 10,
  height = 7,
  dpi = 300
)
