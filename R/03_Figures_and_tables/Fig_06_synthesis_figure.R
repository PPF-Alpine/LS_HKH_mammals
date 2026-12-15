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

border_segments <- st_read(
  file.path(
    data_storage_path,
    "Datasets/GADM/border_segments_GADM.shp"
  ))

plot(border_segments)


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
  "33" = "#3b4994")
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
pa_non_border <- pa_plot |>
  dplyr::filter(pa_type == "Non-border")

# Dissolve shared edges so adjacent border TPCAs share one outline
pa_border <- pa_plot |>
  dplyr::filter(pa_type == "Border") |>
  sf::st_geometry() |>
  sf::st_union() |>
  sf::st_as_sf()

cell_size <- terra::res(border_tertiles)

p_a <- ggplot() +
  geom_tile(
    data = map_df,
    aes(x = x, y = y, fill = map_class, alpha = opacity),
    width = cell_size[1],
    height = cell_size[2]
  ) +
  geom_sf(
    data = pa_border,
    fill = "transparent",
    colour = "grey25",
    linewidth = 0.3
  ) +
  geom_sf(
    data = border_segments,
    fill = NA,
    colour = "grey35",
    linewidth = 0.1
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

plot(p_a)


#----------------------------------------------------------#
# Panel B bar chart
#----------------------------------------------------------#


# Identify globally threatened species across all rows for each species
global_status <- species_list |>
  transmute(
    species = str_squish(species),
    status = str_to_lower(str_squish(status_summary_global))
  ) |>
  filter(!is.na(species), species != "") |>
  group_by(species) |>
  summarise(
    globally_threatened = any(status %in% c("threatened", "threathened")),
    .groups = "drop"
  )

# Count each species once per country pair
country_pair_summary <- species_list |>
  filter(transboundary == TRUE) |>
  transmute(
    species = str_squish(species),
    country_pair = as.character(country_pairs)
  ) |>
  separate_longer_delim(country_pair, delim = ";") |>
  mutate(country_pair = str_squish(country_pair)) |>
  filter(
    !is.na(species), species != "",
    !is.na(country_pair), !country_pair %in% c("", "NA")
  ) |>
  distinct(country_pair, species) |>
  left_join(global_status, by = "species", relationship = "many-to-one") |>
  summarise(
    n_species = n(),
    n_threatened = sum(globally_threatened),
    .by = country_pair
  ) |>
  arrange(desc(n_species), country_pair)

country_pair_summary

# 
p_transboundary <- ggplot(
  country_pair_summary,
  aes(y = reorder(country_pair, n_species))
) +
  geom_col(aes(x = n_species, fill = "Other shared species"), width = 0.85) +
  geom_col(
    aes(x = n_threatened, fill = "Globally threatened"),
    width = 0.72
  ) +
  geom_text(aes(x = n_species, label = n_species), hjust = -0.25, size = 10) +
  scale_fill_manual(
    values = c(
      "Globally threatened" = "#245A81",
      "Other shared species" = "#C9DCEB"
    ),
    breaks = c("Globally threatened", "Other shared species"),
    name = NULL
  ) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.12))) +
  labs(x = "Number of shared mammal species", y = NULL) +
  theme_minimal(base_size = 18) +
  theme(
    legend.position = "bottom",
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank()
  )

plot(p_transboundary)

#----------------------------------------------------------#
# Panel B | Transboundary mammal richness by border segment
#----------------------------------------------------------#

# borders
stopifnot(
  all(sf::st_geometry_type(border_segments) %in%
        c("LINESTRING", "MULTILINESTRING"))
)

richness_breaks <- c(70, 110, 150, 190, 230, 280)
richness_labels <- c(
  "70 to <110",
  "110 to <150",
  "150 to <190",
  "190 to <230",
  "230 to <280"
)
richness_widths <- c(0.35, 0.85, 1.6, 2.8, 4.5)
richness_colours <- c("#B5CFE3", "#84AFCE", "#5288B3", "#2C608D", "#12365B")

# Join species counts and assign a richness class to each segment
border_segments_richness <- border_segments |>
  dplyr::mutate(seg_id = as.character(seg_id)) |>
  dplyr::left_join(
    species_list_transb |>
      dplyr::transmute(seg_id = as.character(seg_id), n_species),
    by = "seg_id",
    relationship = "many-to-one"
  ) |>
  dplyr::mutate(
    richness_class = cut(
      n_species,
      breaks = richness_breaks,
      labels = richness_labels,
      right = FALSE
    )
  )

# Check segments omitted from the map
border_segments_richness |>
  sf::st_drop_geometry() |>
  dplyr::filter(is.na(richness_class)) |>
  dplyr::distinct(seg_id, n_species)

p_b <- ggplot() +
  geom_sf(
    data = dplyr::filter(border_segments_richness, !is.na(richness_class)),
    aes(linewidth = richness_class, colour = richness_class),
    lineend = "butt",
    show.legend = TRUE
  ) +
  scale_linewidth_manual(
    limits = richness_labels,
    values = richness_widths,
    guide = "none"
  ) +
  scale_colour_manual(
    limits = richness_labels,
    values = richness_colours,
    name = "Transboundary mammal\nspecies richness",
    guide = guide_legend(
      override.aes = list(linewidth = richness_widths)
    )
  ) +
  coord_sf(expand = FALSE) +
  theme_void() +
  theme(
    legend.position = "right",
    legend.title = element_text(size = 15),
    legend.text = element_text(size = 15)
  )

plot(p_b)


#----------------------------------------------------------#
# Save
#----------------------------------------------------------#

output_dir <- file.path(
  data_storage_path,
  "MS_FIG_TABL/Figures/pre_inkscape"
)

ggsave(
  filename = file.path(
    output_dir,
    "FIG_05_synthesis_p_a.svg"
  ),
  plot = p_a,
  device = svglite::svglite,
  width = 13,
  height = 7
)

ggsave(
  filename = file.path(
    output_dir,
    "FIG_05_synthesis_bargraph.svg"
  ),
  plot = p_transboundary,
  device = svglite::svglite,
  width = 13,
  height = 7
)

ggsave(
  filename = file.path(
    output_dir,
    "FIG_05_synthesis_p_b.svg"
  ),
  plot = p_b,
  device = svglite::svglite,
  width = 13,
  height = 7,
  bg = "transparent"
)


# this figure has further been processed using inkscape
#----------------------------------------------------------#

