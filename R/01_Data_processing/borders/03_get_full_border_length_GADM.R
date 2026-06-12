
library(sf)
library(dplyr)
library(purrr)
library(lwgeom)
library(terra)
library(geodata)

#---------------------------------------------#
#  get HKH country polygons from GADM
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
  st_make_valid()

# use GADM country name field
countries_hkh <- countries_hkh |>
  rename(name = GID_0)

# projected CRS for border lengths in metres
countries_hkh <- st_transform(countries_hkh, 8857)

# tolerance in metres
tol <- 1000

#---------------------------------------------#
# find neighbouring country pairs
#---------------------------------------------#

countries_hkh_buf <- st_buffer(countries_hkh, dist = tol)

touch_list <- st_intersects(countries_hkh_buf)

country_pairs <- tibble(
  i = rep(seq_along(touch_list), lengths(touch_list)),
  j = unlist(touch_list)
) |>
  filter(i < j)

#---------------------------------------------#
# extract shared border for each country pair
#---------------------------------------------#

pairwise_borders <- map_dfr(seq_len(nrow(country_pairs)), function(k) {
  
  i <- country_pairs$i[k]
  j <- country_pairs$j[k]
  
  message("Processing: ", countries_hkh$name[i], " - ", countries_hkh$name[j])
  
  g <- st_intersection(
    st_boundary(countries_hkh[i, ]),
    st_buffer(st_boundary(countries_hkh[j, ]), dist = tol)
  )
  
  if (nrow(g) == 0) return(NULL)
  
  g <- st_collection_extract(g, "LINESTRING", warn = FALSE)
  if (nrow(g) == 0) return(NULL)
  
  g$country_a <- countries_hkh$name[i]
  g$country_b <- countries_hkh$name[j]
  g
}) |>
  st_as_sf()

#---------------------------------------------#
# summarise
#---------------------------------------------#

pairwise_border_lengths <- pairwise_borders |>
  st_transform(8857) |>
  group_by(country_a, country_b) |>
  summarise(
    geometry = st_line_merge(st_union(geometry)),
    .groups = "drop"
  ) |>
  mutate(
    pair_id = paste(country_a, country_b, sep = "_"),
    border_length_m = as.numeric(st_length(geometry)),
    border_length_km = border_length_m / 1000,
    seg_id = row_number()
  )