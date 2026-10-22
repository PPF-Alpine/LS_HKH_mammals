#----------------------------------------------------------#
# SYNTHESIS FIGURE
# A = Shared transboundary species
# B = Protection gaps in high-biodiversity border areas
# C = Species-level protected range
#----------------------------------------------------------#

library(terra)
library(sf)
library(dplyr)
library(tidyr)
library(readxl)
library(ggplot2)
library(ggbeeswarm)
library(patchwork)

source(here::here("R/00_Config_file.R"))


#----------------------------------------------------------#
# LOAD COMMON DATA
#----------------------------------------------------------#

# border segments
border <- st_read(
  file.path(
    data_storage_path,
    "Output/transboundary/borders_segments_100_countrypairs.shp"
  )
)

# species list
species_list <- read.csv(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.csv"
  )
)

# transboundary species by segment
species_list_transb <- read_excel(
  file.path(
    data_storage_path,
    "Output/transboundary/border_species/transboundary_species_segments.xlsx"
  )
) |>
  filter(transboundary == "yes")


#==========================================================#
# PANEL A
# SHARED TRANSBOUNDARY SPECIES
#==========================================================#

# threatened transboundary species richness raster
glob <- rast(
  file.path(
    data_storage_path,
    "Output/biodiv_dimensions/transb_threat_species_richness.tif"
  )
)

plot(glob)


dem <- rast(
  file.path(
    data_storage_path,
    "Datasets/DEM_HKH/DEM_HKH.tif"
  )
)

plot(dem)

# number of transboundary species per border segment
seg_id_richness_all <- species_list_transb |>
  group_by(seg_id) |>
  summarise(
    richness = n_distinct(species),
    .groups = "drop"
  )

border_plot <- border |>
  left_join(
    seg_id_richness_all,
    by = "seg_id"
  ) |>
  mutate(
    richness = replace_na(richness, 0)
  ) |>
  st_transform(
    crs = crs(glob)
  )

# raster dataframe
glob_df <- as.data.frame(
  glob,
  xy = TRUE,
  na.rm = FALSE
)

names(glob_df)[3] <- "threatened_richness"


# panel A
p_a <- ggplot() +
  
  geom_raster(
    data = glob_df,
    aes(
      x = x,
      y = y,
      fill = threatened_richness
    )
  ) +
  
  geom_sf(
    data = border_plot,
    aes(
      linewidth = richness
    ),
    colour = "black",
    lineend = "round",
    na.rm = TRUE
  ) +
  
  scale_fill_viridis_c(
    option = "inferno",
    direction = -1,
    begin = 0.15,
    end = 0.95,
    na.value = "white",
    name = "Threatened\ntransboundary\nspecies richness"
  ) +
  
  scale_linewidth(
    range = c(0.15, 2.8),
    name = "Transboundary\nspecies richness"
  ) +
  
  coord_sf(
    crs = st_crs(border_plot),
    expand = FALSE
  ) +
  
  labs(
    title = "Shared species"
  ) +
  
  theme_void() +
  
  theme(
    legend.position = "right",
    plot.title = element_text(
      size = 12,
      face = "bold",
      hjust = 0
    ),
    legend.title = element_text(size = 8),
    legend.text = element_text(size = 7)
  )


#==========================================================#
# PANEL B
# HIGH BIODIVERSITY IMPORTANCE + PCA PROTECTION GAPS
#==========================================================#

# biodiversity importance raster
biodiv_imp <- rast(
  file.path(
    data_storage_path,
    "Output/biodiv_dimensions/biodiv_importance_equal_weighted.tif"
  )
)

# protected areas
pa <- st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL_clean.shp"
) |>
  st_make_valid()


#----------------------------------------------------------#
# define highest biodiversity importance tertile
#----------------------------------------------------------#

q67 <- quantile(
  values(biodiv_imp),
  probs = 2 / 3,
  na.rm = TRUE
)

high_biodiv <- biodiv_imp >= q67


#----------------------------------------------------------#
# create 10-km border region
#----------------------------------------------------------#

border_proj <- border |>
  st_transform(8857)

border_buffer <- border_proj |>
  st_buffer(dist = 10000) |>
  st_union() |>
  st_make_valid()

border_buffer <- border_buffer |>
  st_transform(
    st_crs(crs(biodiv_imp))
  )

border_v <- vect(border_buffer)


#----------------------------------------------------------#
# high biodiversity importance within border region
#----------------------------------------------------------#

high_border <- mask(
  high_biodiv,
  border_v
)

high_border[
  high_border == 0
] <- NA


#----------------------------------------------------------#
# rasterize protected areas
#----------------------------------------------------------#

pa_plot <- pa |>
  st_transform(
    st_crs(crs(biodiv_imp))
  )

pa_v <- vect(pa_plot)

pa_r <- rasterize(
  pa_v,
  biodiv_imp,
  field = 1,
  background = 0
)

plot(pa_r)

#----------------------------------------------------------#
# classify protection gap
# 1 = unprotected
# 2 = protected
#----------------------------------------------------------#

gap_r <- ifel(
  high_border == 1 & pa_r == 0,
  1,
  ifel(
    high_border == 1 & pa_r == 1,
    2,
    NA
  )
)

names(gap_r) <- "protection"


# dataframe
gap_df <- as.data.frame(
  gap_r,
  xy = TRUE,
  na.rm = TRUE
) |>
  mutate(
    protection = factor(
      protection,
      levels = c(1, 2),
      labels = c(
        "Unprotected priority area",
        "Protected priority area"
      )
    )
  )


#----------------------------------------------------------#
# keep only PA parts in border region
#----------------------------------------------------------#

pa_border <- st_intersection(
  pa_plot,
  border_buffer
)
plot(pa_border$geometry)

# panel B
p_b <- ggplot() +
  
  geom_tile(
    data = gap_df,
    aes(
      x = x,
      y = y,
      fill = protection
    )
  ) +
  
  geom_sf(
    data = pa_border,
    fill = NA,
    colour = "grey20",
    linewidth = 0.1
  ) +
  
  geom_sf(
    data = st_transform(
      border,
      st_crs(crs(biodiv_imp))
    ),
    colour = "black",
    linewidth = 0.1
  ) +
  
  scale_fill_manual(
    values = c(
      "Unprotected priority area" = "#FDBB30",
      "Protected priority area"   = "#7A0177"
    ),
    name = NULL
  ) +
  
  coord_sf(
    crs = st_crs(crs(biodiv_imp)),
    expand = FALSE
  ) +
  
  labs(
    title = "Priority gaps"
  ) +
  
  theme_void() +
  
  theme(
    legend.position = "bottom",
    legend.text = element_text(size = 8),
    plot.title = element_text(
      size = 12,
      face = "bold",
      hjust = 0
    )
  )

plot(p_b)
#==========================================================#
# PANEL C
# SPECIES-LEVEL PROTECTED RANGE
#==========================================================#

sp_pa <- species_list |>
  select(
    species,
    protected_overlap_pct,
    transboundary,
    status_code_global
  ) |>
  distinct() |>
  filter(
    !is.na(protected_overlap_pct)
  )


# median protected range
median_pa <- median(
  sp_pa$protected_overlap_pct,
  na.rm = TRUE
)


p_c <- ggplot(
  sp_pa,
  aes(
    x = "",
    y = protected_overlap_pct
  )
) +
  
  geom_quasirandom(
    width = 0.04,
    alpha = 0.45,
    size = 1.1,
    colour = "#be64ac"
  ) +
  
  geom_violin(
    width = 0.10,
    fill = NA,
    colour = "black",
    linewidth = 0.5,
    trim = TRUE
  ) +
  
  geom_point(
    aes(
      x = "",
      y = median_pa
    ),
    size = 2,
    shape = 21,
    fill = "white",
    colour = "black",
    inherit.aes = FALSE
  ) +
  
  scale_y_continuous(
    limits = c(0, 100),
    breaks = seq(0, 100, 25),
    expand = expansion(
      mult = c(0, 0.02)
    )
  ) +
  
  scale_x_discrete(
    expand = expansion(
      add = 0.08
    )
  ) +
  
  labs(
    title = "Species protection",
    y = "Protected HKH range (%)",
    x = NULL
  ) +
  
  theme_bw() +
  
  theme(
    plot.title = element_text(
      size = 12,
      face = "bold",
      hjust = 0
    ),
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(
      linewidth = 0.25,
      colour = "grey85"
    ),
    axis.title.y = element_text(size = 9),
    axis.text.y = element_text(size = 8)
  )

plot(p_c)
#==========================================================#
# COMBINE FIGURE
#==========================================================#

comb <- p_a / (
  p_b + p_c +
    plot_layout(widths = c(1.5, 0.5))
) +
  
  plot_layout(
    heights = c(1, 1)
  ) +
  
  plot_annotation(
    tag_levels = "A",
    theme = theme(
      plot.tag = element_text(
        size = 14,
        face = "bold"
      )
    )
  )

comb


#==========================================================#
# SAVE
#==========================================================#

ggsave(
  filename = file.path(
    data_storage_path,
    "Output/synthesis/synthesis_figure.svg"
  ),
  plot = comb,
  width = 14,
  height = 14,
  dpi = 300,
  bg = "white"
)


#==========================================================#
# ONLY border shared species + protected/unprotected
#==========================================================#
dem <- rast(
  file.path(
    data_storage_path,
    "Datasets/DEM_HKH/DEM_HKH.tif"
  )
)

plot(dem)


pa_plot <- pa |>
  st_transform(
    st_crs(crs(biodiv_imp))
  )

pa_v <- vect(pa_plot)


# Extract protected sections of the border, retaining richness
# Use planar geometry operations
sf_use_s2(FALSE)

pa_clean <- pa_plot |>
  st_transform(st_crs(biodiv_imp)) |>
  st_make_valid()

border_protected <- st_intersection(
  border_plot |>
    st_transform(st_crs(pa_clean)) |>
    st_make_valid(),
  st_union(pa_clean)
)

# Restore spherical geometry operations
sf_use_s2(TRUE)

# 
onlyborder <- ggplot() +
  tidyterra::geom_spatraster(
    data = dem,
    maxcell = 500000
  ) +
  scale_fill_gradientn(
    colours = c( "#E8E5D2",  # pale cream
                 "#E8DFB1",
                 "#E3D292",  # light beige
                 "#C6B58C",
                 "#A99B82",  # sandy brown
                 "#D8D5CA",
                 "#F5F4EF",
                 "#FFFFFF"),
    na.value = "transparent",
    guide = "none"
  ) +
  
  geom_sf(
    data = border_plot,
    aes(linewidth = richness),
    colour = "black",
    lineend = "round",
    na.rm = TRUE
  ) +
  geom_sf(
    data = border_protected,
    aes(linewidth = richness, colour = "Protected"),
    lineend = "round",
    na.rm = TRUE,
    show.legend = c(colour = TRUE, linewidth = FALSE)
  ) +
  scale_linewidth(
    range = c(0.15, 2.8),
    name = "Shared species across HKH countries"
  ) +
  scale_colour_manual(
    name = NULL,
    values = c("Protected" = "#19A34A")
  ) +
  guides(
    linewidth = guide_legend(order = 1),
    colour = guide_legend(
      order = 2,
      override.aes = list(linewidth = 1.5)
    )
  ) +
  coord_sf(
    crs = st_crs(border_plot),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    legend.position = "right",
    plot.title = element_text(
      size = 12,
      face = "bold",
      hjust = 0
    ),
    legend.title = element_text(size = 18),
    legend.text = element_text(size = 15)
  )

plot(onlyborder)


ggsave(
  filename = file.path(
    data_storage_path,
    "Output/synthesis/onlyborder_protected.svg"
  ),
  plot = onlyborder,
  width = 18,
  height = 10,
  dpi = 300,
  bg = "white"
)


glob_bg <- terra::ifel(!is.na(glob), 1, NA)

svg(
  filename = file.path(
    data_storage_path,
    "Output/synthesis/grey_hkh.svg"
  ),
  width = 18,
  height = 10
)

plot(
  glob_bg,
  col = "grey68",
  legend = FALSE,
  axes = FALSE,
  box = FALSE,
  main = ""
)

dev.off()


# Close the SVG device opened before the error
dev.off()

# Load world polygons
world <- rnaturalearth::ne_countries(
  scale = "small",
  returnclass = "sf"
)

svg(
  filename = file.path(
    data_storage_path,
    "Output/synthesis/grey_world.svg"
  ),
  width = 18,
  height = 10
)

par(mar = c(0, 0, 0, 0))

plot(
  sf::st_geometry(world),
  col = "grey68",
  border = NA,
  axes = FALSE,
  main = ""
)

dev.off()



world_round <- world |>
  sf::st_transform("+proj=robin +datum=WGS84 +units=m") |>
  sf::st_make_valid() |>
  sf::st_union()

svg(
  filename = file.path(
    data_storage_path,
    "Output/synthesis/grey_world_round.svg"
  ),
  width = 18,
  height = 10,
  bg = "transparent"
)

par(mar = c(0, 0, 0, 0))

plot(
  world_round,
  col = "grey68",
  border = NA,
  axes = FALSE,
  main = ""
)

dev.off()



# Central 20% of the raster extent
e <- ext(glob)
cx <- (xmin(e) + xmax(e)) / 2
cy <- (ymin(e) + ymax(e)) / 2

crop_extent <- ext(
  cx - 0.1 * (xmax(e) - xmin(e)),
  cx + 0.1 * (xmax(e) - xmin(e)),
  cy - 0.1 * (ymax(e) - ymin(e)),
  cy + 0.1 * (ymax(e) - ymin(e))
)

glob_crop <- crop(glob, crop_extent)

# Coarsen cells to make the raster structure visible
glob_crop <- aggregate(
  glob_crop,
  fact = 5,
  fun = "mean",
  na.rm = TRUE
)

svg(
  filename = file.path(
    data_storage_path,
    "Output/synthesis/raster_example.svg"
  ),
  width = 5,
  height = 5,
  bg = "transparent"
)

par(mar = c(0, 0, 0, 0))

plot(
  glob_crop,
  col = viridisLite::viridis(100),
  legend = FALSE,
  axes = FALSE,
  box = FALSE,
  main = "",
  smooth = FALSE
)

dev.off()
