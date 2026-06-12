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
# get border segments
#---------------------------------------------#

border_segments <- sf::st_read(paste0(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp"))
plot(border_segments$geom)

# read HKH countries again
countries <- ne_countries(scale = "medium", returnclass = "sf")

hkh_countries <- c("Afghanistan", "Pakistan", "India", "Nepal",
                   "Bhutan", "China", "Myanmar", "Bangladesh","Kashmir")

countries_hkh <- countries |>
  filter(name %in% hkh_countries) |>
  st_make_valid() |>
  st_transform(st_crs(border_segments))

#plot(countries_hkh$geometry)

#---------------------------------------------#
# create buffer around border segments
#---------------------------------------------#

buffer_dist <- 10000  # 10 km

border_buffer <- st_buffer(border, dist = buffer_dist)

#---------------------------------------------#
# create side-specific buffers
#---------------------------------------------#

make_border_sides_pair <- function(border_row, countries_hkh, border_buffer) {
  
  seg_id <- border_row$seg_id
  ctry_a <- border_row$country_a
  ctry_b <- border_row$country_b
  
  buf <- border_buffer |> 
    filter(seg_id == !!seg_id)
  
  poly_a <- countries_hkh |> 
    filter(name == ctry_a)
  
  poly_b <- countries_hkh |> 
    filter(name == ctry_b)
  
  side_a <- st_intersection(buf, poly_a) |>
    mutate(
      seg_id = seg_id,
      country = ctry_a,
      side = "a"
    )
  
  side_b <- st_intersection(buf, poly_b) |>
    mutate(
      seg_id = seg_id,
      country = ctry_b,
      side = "b"
    )
  
  bind_rows(side_a, side_b)
}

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