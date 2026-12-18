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



# Load configuration file
source(here::here("R/00_Config_file.R"))


#----------------------------------------------------------#
# get PA per country
#----------------------------------------------------------#
hkh_countries <- c("AFG", "PAK", "IND", "NPL",
                   "BTN", "CHN", "MMR", "BGD")

hkh_countries <- c("NPL")

# Function to fetch WDPA data for one country
fetch_wdpa_country <- function(country_iso) {
  message("Downloading WDPA data for: ", country_iso)
  
  wdpar::wdpa_fetch(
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
hkh_boundary <- sf::st_read(file.path(data_storage_path, "Datasets/HKH_boundary/HKH_boundary.shp"))

#  CRS consistent
hkh_boundary <- st_transform(hkh_boundary, st_crs(wdpa_hkh))

# Fix geometries 
wdpa_hkh <- st_make_valid(wdpa_hkh)
hkh_boundary <- st_make_valid(hkh_boundary)

# Clip protected areas to  boundary
wdpa_hkh_clip <- st_intersection(wdpa_hkh, hkh_boundary)



#----------------------------------------------------------#
#    get all the metadata
#----------------------------------------------------------#

PA_metadata <- wdpa_hkh_clip |>
  select(WDPA_PID, WDPAID, NAME, DESIG_ENG, DESIG_TYPE, IUCN_CAT, GOV_TYPE, ISO3) |>
  sf::st_drop_geometry()


# save the clipped protected areas where 01_clean_PAs.R reads them
sf::st_write(
  wdpa_hkh_clip,
  file.path(data_storage_path, "Datasets/protected_areas/PA_HKH/pa_in_hkh.gpkg"),
  delete_dsn = TRUE
)