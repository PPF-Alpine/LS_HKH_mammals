#install.packages("geodata")  
library(geodata)
library(sf)
library(dplyr)
library(purrr)
library(tibble)

# Load configuration file (packages, functions, data_storage_path)
source(here::here("R/00_Config_file.R"))


#---------------------------------------------#
# get border data from GADM 
#---------------------------------------------#

gadm_folder <- file.path(data_storage_path, "Datasets/GADM")
#dir.create(gadm_folder, recursive = TRUE, showWarnings = FALSE)

countries <- geodata::gadm(
  country = c("AFG", "BGD", "BTN", "CHN", "IND", "MMR", "NPL", "PAK"),
  level = 0,
  version = "4.1",
  path = gadm_folder
)

# Convert to sf 
countries_sf <- sf::st_as_sf(countries)


#----------------------------------------------------------#
# Prepare countries and HKH boundary
#----------------------------------------------------------#

# Regional projection with metre units
# Distances are approximate ground distances across the HKH
crs_hkh <- paste(
  "+proj=aeqd +lat_0=30 +lon_0=85",
  "+datum=WGS84 +units=m +no_defs"
)

countries_sf <- sf::st_as_sf(countries) |>
  st_transform(crs_hkh) |>
  st_make_valid() |>
  group_by(COUNTRY) |>
  summarise(.groups = "drop")

hkh_border <- st_read(
  file.path(
    data_storage_path,
    "Datasets/HKH_boundary/HKH_Boundary.shp"
  )
) |>
  st_transform(crs_hkh) 

# add a buffer around border for the clipping 
hkh_border <- st_buffer(hkh_border, dist = 100000)

# Original country boundaries, before clipping
country_boundaries <- st_boundary(st_geometry(countries_sf))


#----------------------------------------------------------#
# Extract shared international borders, then clip to HKH
#----------------------------------------------------------#

pairs <- combn(seq_len(nrow(countries_sf)), 2)

pairwise_borders <- map_dfr(seq_len(ncol(pairs)), function(k) {
  
  i <- pairs[1, k]
  j <- pairs[2, k]
  
  # Shared boundaries between these two countries
  g <- st_intersection(
    country_boundaries[i],
    country_boundaries[j]
  )
  
  # Restrict to the actual HKH polygon
  g <- st_intersection(g, hkh_border)
  
  # Keep line components only; exclude isolated point contacts
  g <- suppressWarnings(st_collection_extract(g, "LINESTRING"))
  g <- g[!st_is_empty(g)]
  
  if (length(g) == 0) return(NULL)
  
  # Join connected pieces before segmentation
  g <- st_union(g)
  
  if (any(st_geometry_type(g) == "MULTILINESTRING")) {
    g <- st_line_merge(g)
  }
  
  g <- st_cast(g, "LINESTRING")
  g <- g[as.numeric(st_length(g)) > 0]
  
  if (length(g) == 0) return(NULL)
  
  st_sf(
    country_a = countries_sf$COUNTRY[i],
    country_b = countries_sf$COUNTRY[j],
    geometry = g
  )
})

if (nrow(pairwise_borders) == 0) {
  stop("No shared border lines found. Check boundary gaps or overlaps.")
}

pairwise_borders <- pairwise_borders |>
  mutate(
    country_pair = paste(country_a, country_b, sep = "–"),
    border_part_id = row_number()
  )


#----------------------------------------------------------#
# there is a gap between the china nepal border --> cleaning in ARCGIS PRO
#----------------------------------------------------------#


st_write(
  pairwise_borders,
  file.path(data_storage_path, "Datasets/GADM/prelim/pairwise_borders.shp"),
  layer = "borders",
  delete_layer = TRUE
)


#----------------------------------------------------------#
# read in the cleaned shp
#----------------------------------------------------------#

pairwise_borders <- st_read(
  file.path(
    data_storage_path,
    "Datasets/GADM/prelim/pairwise_borders_clean.shp"
  ))

pairwise_borders <- pairwise_borders |>
  rename(
    country_a = contry_,
    country_b = cntry_b,
    country_pair = cntry_p,
    border_part_id = brdr_p_
  ) |>
  mutate(
    country_pair = str_replace_all(country_pair, fixed("?"), "-")
  ) |>
  arrange(border_part_id) |>
  mutate(border_part_id = row_number())

x11()
plot(pairwise_borders)

#----------------------------------------------------------#
# there is a gap between the china nepal border --> cleaning in ARCGIS PRO
#----------------------------------------------------------#
st_write(
  pairwise_borders,
  file.path(data_storage_path, "Datasets/GADM/pairwise_borders_FINAL.shp"),
  delete_layer = TRUE
)

