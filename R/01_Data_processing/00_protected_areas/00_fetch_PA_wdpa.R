#----------------------------------------------------------#
# 1. Set up  -----
#----------------------------------------------------------#
library(here)
#install.packages("wdpar")
#webdriver::install_phantomjs()
library(wdpar)
library(sf)
library(dplyr)
library(purrr)
#install.packages("withr")

if (!require(remotes)) install.packages("remotes")
install.packages("wdpar", repos = "https://cran.rstudio.com/")

temp_lib <- "C:/Users/losch5089/Rlibs"

dir.create(temp_lib, recursive = TRUE, showWarnings = FALSE)
remotes::install_github("prioritizr/prepr", lib = temp_lib)

library(prepr, lib.loc = temp_lib)


# Load configuration file
source(here::here("R/00_Config_file.R"))


#----------------------------------------------------------#
# get PA per country
#----------------------------------------------------------#
hkh_countries <- c("AFG", "PAK", "IND", "NPL",
                   "BTN", "CHN", "MMR", "BGD")

# Function to fetch WDPA data for one country
fetch_wdpa_country <- function(country_iso) {
  message("Downloading WDPA data for: ", country_iso)
  
  wdpa_fetch(
    x = country_iso,
    wait = TRUE
  ) |>
    st_as_sf() |>
    mutate(country_iso = country_iso)
}

# Download and combine WDPA data
wdpa_hkh <- map(hkh_countries, fetch_wdpa_country) %>%
  bind_rows()

# Read HKH boundary
hkh_boundary <- st_read(
  "~/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/HKH_boundary/HKH_boundary.shp"
)

# Make CRS consistent
hkh_boundary <- st_transform(hkh_boundary, st_crs(wdpa_hkh))

# Fix geometries if needed
wdpa_hkh <- st_make_valid(wdpa_hkh)
hkh_boundary <- st_make_valid(hkh_boundary)

# Clip protected areas to HKH boundary
wdpa_hkh_clip <- st_intersection(wdpa_hkh, hkh_boundary)


#----------------------------------------------------------#
#     clean PAs
#----------------------------------------------------------#

clean_PAs <- wdpa_clean(wdpa_hkh) 

#----------------------------------------------------------#
#     overlap with mountain
#----------------------------------------------------------#
# Reproject 
if (!sf::st_crs(clean_PAs) == sf::st_crs(mountain_range)) {
  mountain_range <- sf::st_transform(mountain_range, sf::st_crs(clean_PAs))
}

# intersect with mountain range for each category
intersected_PAs <- clean_PAs |>
  filter(sf::st_intersects(geometry, mountain_range, sparse = FALSE))

# previous gave error with intersection. this works..
intersected_PAs <- clean_PAs |>
  filter(apply(sf::st_intersects(geometry, mountain_range, sparse = FALSE), 1, any))

#----------------------------------------------------------#
#    get all the metadata
#----------------------------------------------------------#

PA_metadata <- intersected_PAs |>
  select(WDPA_PID, WDPAID, NAME, DESIG_ENG, DESIG_TYPE, IUCN_CAT, GOV_TYPE, ISO3) |>
  sf::st_drop_geometry()

