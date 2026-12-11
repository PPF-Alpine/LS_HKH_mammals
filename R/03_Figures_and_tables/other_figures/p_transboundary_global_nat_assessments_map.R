library(terra)
library(sf)
library(dplyr)
library(ggplot2)
library(patchwork)
library(readxl)

#---------------------------------------------#
# make national and global transboundary threathened map
#-------------------
# load rasters 
nat <- terra::rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/transb_nat_threat_species_richness.tif")
)

glob <- terra::rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/transb_threat_species_richness.tif")
)

# load border
border <- sf::st_read(
  file.path(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp")
)

# project border to raster CRS
border <- border |>
  sf::st_transform(terra::crs(glob))


# prep raster df for plot 
glob_df <- as.data.frame(glob, xy = TRUE, na.rm = FALSE) |>
  rename(richness = species_richness)

nat_df <- as.data.frame(nat, xy = TRUE, na.rm = FALSE) |>
  rename(richness = species_richness)
#---------------------------------------------#
# Load species assessment list
#---------------------------------------------#

species_list_ass_nat <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_updated.xlsx")
) |>
  filter(status_summary_national == "threatened") 

species_list_ass_glob <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_updated.xlsx")
) |>
  filter(status_summary_global == "threatened") 

species_list_transb <- readxl::read_excel(
  file.path(data_storage_path, "Output/transboundary/border_species/transboundary_species_segments.xlsx")
) |>
  filter(transboundary == "yes")

species_list_glob <- species_list_transb |>
  filter(species %in% species_list_ass_glob$species)

species_list_nat <- species_list_transb |>
  filter(species %in% species_list_ass_nat$species)


#---------------------------------------------#
# left join richness to borders 
#---------------------------------------------#
seg_id_richness_nat <- species_list_nat |>
  group_by(seg_id) |>
  summarise(
    richness = n_distinct(species),
    .groups = "drop"
  )

seg_id_richness_glob <- species_list_glob |>
  group_by(seg_id) |>
  summarise(
    richness = n_distinct(species),
    .groups = "drop"
  )

border_nat <- border |>
  left_join(seg_id_richness_nat, by = "seg_id") |>
  mutate(richness = tidyr::replace_na(richness, 0))

border_glob <- border |>
  left_join(seg_id_richness_glob, by = "seg_id") |>
  mutate(richness = tidyr::replace_na(richness, 0))

#---------------------------------------------#
# make maps
#---------------------------------------------#

transbmap_global <- make_transboundary_map(
  richness_df = glob_df,
  border_segments_plot = border_glob,
  tag_title = "Global assessments"
)


transbmap_national <- make_transboundary_map(
  richness_df = nat_df,
  border_segments_plot = border_nat,
  tag_title = "National assessments"
)

#---------------------------------------------#
# combined comparison map
#---------------------------------------------#

transbmap_global_noleg <- transbmap_global +
  theme(legend.position = "none")

comb <- (transbmap_global_noleg | transbmap_national) +
  theme(
    legend.position = "right",
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 14),
    plot.tag = element_text(size = 26)
  )


# save
ggsave(
  filename = paste0(data_storage_path, "Output/threat_assessments/glob_nat_assessments_transboundary_leg.png"),
  plot = comb,
  width = 14,
  height = 5,
  dpi = 300
)
