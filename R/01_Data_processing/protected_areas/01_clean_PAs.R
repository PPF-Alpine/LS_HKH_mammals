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
library(rnaturalearth)
library(stringr)
#install.packages("withr")


# Load configuration file
source(here::here("R/00_Config_file.R"))


pa_in_hkh <- sf::st_read(paste0(data_storage_path, "Datasets/protected_areas/PA_HKH/pa_in_hkh.gpkg"))


#----------------------------------------------------------#
#  clean PAs
#----------------------------------------------------------#

# use wdpar internal function 
clean_PAs <- wdpa_clean(pa_in_hkh,exclude_unesco = FALSE)

#retaining only areas with specified statuses [79ms]
#retaining UNESCO Biosphere Reserves [64ms]
#standardizing field names [54ms]
#standardizing field names [51ms]
#removing points with no reported area [57ms]
#wrapping dateline [219ms]
#repairing geometry [986ms]
#reprojecting data [128ms]
#repairing geometry [323ms]
#further geometry fixes (i.e. buffering by zero) [163ms]
#repairing geometry [310ms]
#snapping geometry to tolerance [74ms]
#repairing geometry [302ms]
#formatting attribute data [50ms]
#erasing overlaps [=================] 186/186 (100%) eta:  0s
#erasing overlaps [10.8s]
#removing slivers [86ms]
#calculating spatial statistics [72ms]
#trimming extra white space characters from fields [55ms]


#----------------------------------------------------------#
# merge duplicates in NAME but with different desig types 
#----------------------------------------------------------#
# there are
merge_names <- c(
  "Khaptad", "Suklaphanta", "Bardia", "Banke",
  "Shey-Phoksundo", "Rara", "Chitwan", "Parsa",
  "Sagarmatha", "Makalu-Barun","Nanda Devi"
)

merge_pattern <- str_c(merge_names, collapse = "|")

pa_merge <- clean_PAs |>
  mutate(
    merge_group = case_when(
      str_detect(NAME, regex(merge_pattern, ignore_case = TRUE)) ~
        str_to_title(str_extract(NAME, regex(merge_pattern, ignore_case = TRUE))),
      TRUE ~ NAME
    )
  ) |>
  group_by(merge_group) |>
  summarise(
    across(
      .cols = -geometry,
      .fns = ~ paste(unique(na.omit(as.character(.x))), collapse = "; ")
    ),
    geometry = st_union(geometry),
    .groups = "drop"
  ) |>
  st_as_sf()

pa_merge |>
  filter(merge_group %in% merge_names) |>
  select(merge_group, NAME, DESIG, DESIG_TYPE)

pa_merge|>
  distinct(DESIG_ENG)|>
  print(n=35)
#----------------------------------------------------------#
# add columns for transboundary PA --
#----------------------------------------------------------#
pa_merge <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL.shp")|>
  select(-transb)

pa_merge <- pa_merge |>
  st_zm(drop = TRUE, what = "ZM") |>   # remove Z/M dimensions
  st_make_valid() |>                   # repair invalid polygons
  st_collection_extract("POLYGON")   

border_segments <- sf::st_read(
  file.path(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs_HKH.gpkg")
)
plot(border_segments)

# Projected CRS: WGS 84 / Equal Earth Greenwich
border_segments <- st_transform(border_segments, 8857) # Equal Earth, meters

# create 10 km buffer
segment_buffers <- st_buffer(border_segments, dist = 10000)

# Make sure CRS matches PA layer
pa_merge <- st_transform(pa_merge, st_crs(border_segments))


# Add yes/no column
pa_merge_tr <- pa_merge |>
  st_make_valid() |>
  mutate(
    transb = if_else(
      lengths(st_intersects(geometry, segment_buffers)) > 0,
      "yes",
      "no"
    )
  )|>
  select(-9)

is.na(pa_merge_tr$transb)

sum(is.na(pa_merge_tr$transb))

pa_merge_tr |>
  count(transb)


#----------------------------------------------------------#
# in which countries are they located ? 
#----------------------------------------------------------#

# Natural Earth countries
countries <- ne_countries(scale = "medium", returnclass = "sf") |>
  select(country = admin, iso_a3 = iso_a3) |>
  st_make_valid()

# Use equal-area CRS for area calculation
equal_area_crs <- 8857

pa_country <- pa_merge_tr |>
  mutate(pa_id = row_number()) |>
  st_make_valid() |>
  st_transform(equal_area_crs)

countries_eq <- countries |>
  st_transform(equal_area_crs)

# Intersect PAs with countries and calculate overlap area
pa_country_overlap <- st_intersection(
  pa_country,
  countries_eq
) |>
  mutate(overlap_area_km2 = as.numeric(st_area(geometry)) / 1e6) |>
  st_drop_geometry()

# Keep country with largest overlap for each PA
pa_country_main <- pa_country_overlap |>
  group_by(pa_id) |>
  slice_max(overlap_area_km2, n = 1, with_ties = FALSE) |>
  ungroup() |>
  select(pa_id, country, iso_a3, overlap_area_km2)

# Join country back to original PA layer
pa_merge_tr_country <- pa_country |>
  left_join(pa_country_main, by = "pa_id")

pa_merge_tr_country <- pa_merge_tr_country |>
  filter(country != "Thailand",
         country != "Tajikistan")

pa_merge_tr_country |>
  st_drop_geometry() |>
  count(country, sort = TRUE)

pa_merge_tr_country |>
  st_drop_geometry() |>
  filter(transb == "yes") |>
  count(country, sort = TRUE)

#----------------------------------------------------------#
# remove overlapping ones with CHN dataset 
#----------------------------------------------------------#

# still to do 


#----------------------------------------------------------#
# save as shp 
#----------------------------------------------------------#

sf::st_write(pa_merge_tr_country,
             "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL.shp",append=FALSE)


