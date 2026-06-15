library(sf)
library(terra)
library(dplyr)
library(purrr)
library(tidyr)
library(stringr)
library(geodata)
library(readxl)

#---------------------------------------------#
# get border segments
#---------------------------------------------#

border <- sf::st_read(
  file.path(data_storage_path, "Output/transboundary/full_borderlenght_countrypairs_HKH.gpkg")
)
#---------------------------------------------#
# either GADM or natural earth
#---------------------------------------------#
#---------------------------------------------#
# get GADM country polygons
#---------------------------------------------#

hkh_iso3 <- c("AFG", "PAK", "IND", "NPL",
              "BTN", "CHN", "MMR", "BGD")

gadm_list <- lapply(hkh_iso3, function(x) {
  geodata::gadm(
    country = x,
    level = 0,
    path = file.path(data_storage_path, "Datasets", "GADM")
  )
})

countries_hkh <- do.call(rbind, gadm_list) |>
  st_as_sf() |>
  st_make_valid() |>
  rename(name = GID_0)

# match CRS of border
countries_hkh <- st_transform(countries_hkh, st_crs(border))


#---------------------------------------------#
# get border segments and natural earth polygons
#---------------------------------------------#

border_segments <- sf::st_read(paste0(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs_HKH.gpkg"))
plot(border_segments$geom)

# read HKH countries again
countries <- ne_countries(scale = "medium", returnclass = "sf")

hkh_countries <- c("Afghanistan", "Pakistan", "India", "Nepal",
                   "Bhutan", "China", "Myanmar", "Bangladesh","Kashmir")

countries_hkh <- countries |>
  filter(name %in% hkh_countries) |>
  st_make_valid() |>
  st_transform(st_crs(border_segments))

plot(countries_hkh$geometry)

#---------------------------------------------#
# create buffer around border segments
#---------------------------------------------#

buffer_dist <- 10000  # 10 km

border_buffer <- st_buffer(border, dist = buffer_dist)

#---------------------------------------------#
# create side-specific buffers
#---------------------------------------------#

border_sides <- purrr::map_dfr(
  seq_len(nrow(border)),
  function(i) {
    make_border_sides_pair(
      border_row = border[i, ],
      countries_hkh = countries_hkh,
      border_buffer = border_buffer
    )
  }
) |>
  st_make_valid()

plot(st_geometry(border_sides))

#---------------------------------------------#
# get species list and raster files
#---------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/full_species_LS.xlsx")
)

target_species <- unique(species_list$species)
target_keys <- str_replace_all(target_species, " ", "_")

in_dir <- file.path(data_storage_path, "Datasets", "species_list", "rasterfiles")

files <- list.files(
  in_dir,
  pattern = "_elev_masked\\.tif$",
  full.names = TRUE
)

file_species_keys <- tools::file_path_sans_ext(basename(files)) |>
  str_remove("_elev_masked$")

files_subset <- files[file_species_keys %in% target_keys]

message("Found ", length(files_subset), " rasters for target species.")



#---------------------------------------------#
# extract species presence on each side
#---------------------------------------------#

presence_sides_long <- purrr::map_dfr(
  files_subset,
  extract_species_presence_sides,
  border_sides_sf = border_sides
)

transboundary_by_segment <- presence_sides_long |>
  filter(status == "ok") |>
  select(seg_id, species, side, presence) |>
  pivot_wider(
    names_from = side,
    values_from = presence,
    values_fill = 0
  ) |>
  mutate(
    transboundary = ifelse(a == 1 & b == 1, "yes", "no")
  )

transboundary_by_segment <- transboundary_by_segment |>
  left_join(
    border |> 
      st_drop_geometry() |> 
      select(seg_id, country_a, country_b, pair_id),
    by = "seg_id"
  )

species_transboundary <- transboundary_by_segment |>
  group_by(species) |>
  summarise(
    transboundary = ifelse(any(transboundary == "yes"), "yes", "no"),
    n_transboundary_borders = sum(transboundary == "yes"),
    .groups = "drop"
  )


sum(species_transboundary$transboundary == "yes")

#---------------------------------------------#
# write to xlsx 
#---------------------------------------------#

writexl::write_xlsx(transboundary_by_segment,
                    (paste0(data_storage_path,"Output/transboundary/border_species/transboundary_species_segments.xlsx")))


