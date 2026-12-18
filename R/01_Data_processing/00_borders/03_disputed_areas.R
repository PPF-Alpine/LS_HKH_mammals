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
# Extract shared international borders, for disputed borders and not disputed borders 
#----------------------------------------------------------#
# Keep the boundaries in the same row order as the GADM features
country_boundaries <- sf::st_boundary(sf::st_geometry(countries_sf))

stopifnot(!anyNA(countries_sf$GID_0))
is_z <- startsWith(as.character(countries_sf$GID_0), "Z")

pairs <- combn(seq_len(nrow(countries_sf)), 2)

pairwise_borders <- purrr::map_dfr(seq_len(ncol(pairs)), function(k) {
  i <- pairs[1, k]
  j <- pairs[2, k]
  
  # Extract the shared boundary and clip it to the HKH
  g <- sf::st_intersection(country_boundaries[i], country_boundaries[j])
  
  # Drop contacts that consist only of points
  g <- suppressWarnings(sf::st_collection_extract(g, "LINESTRING"))
  g <- g[!sf::st_is_empty(g)]
  
  if (length(g) == 0) return(NULL)
  
  # Merge connected pieces, then keep one feature per line part
  g <- sf::st_union(g)
  
  if (any(sf::st_geometry_type(g) == "MULTILINESTRING")) {
    g <- sf::st_line_merge(g)
  }
  
  g <- sf::st_cast(g, "LINESTRING")
  g <- g[as.numeric(sf::st_length(g)) > 0]
  
  if (length(g) == 0) return(NULL)
  
  sf::st_sf(
    gid_a = countries_sf$GID_0[i],
    gid_b = countries_sf$GID_0[j],
    country_a = countries_sf$COUNTRY[i],
    country_b = countries_sf$COUNTRY[j],
    disputed = is_z[i] || is_z[j],
    geometry = g
  )
})

if (nrow(pairwise_borders) == 0) {
  stop("No shared border lines found. Check boundary gaps or overlaps.")
}

pairwise_borders <- pairwise_borders |>
  dplyr::mutate(
    pair_name = paste(country_a, country_b, sep = " - "),
    part_id = dplyr::row_number()
  )

disputed_borders <- pairwise_borders |>
  dplyr::filter(disputed)

other_borders <- pairwise_borders |>
  dplyr::filter(!disputed)

sf::st_write(
  disputed_borders,
  file.path(gadm_folder, "hkh_borders_disputed.shp"),
  delete_layer = TRUE
)

sf::st_write(
  other_borders,
  file.path(gadm_folder, "hkh_borders_other.shp"),
  delete_layer = TRUE
)
