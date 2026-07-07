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
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_clip.shp")|>
  select(-transb)

pa_merge <- pa_merge |>
  st_zm(drop = TRUE, what = "ZM") |>   # remove Z/M dimensions
  st_make_valid() |>                   # repair invalid polygons
  st_collection_extract("POLYGON")   

border_segments <- sf::st_read(
  file.path(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs_HKH.gpkg")
)
plot(border_segments)

# Make sure CRS matches PA layer
pa_merge <- st_transform(pa_merge, st_crs(border_segments))

buffer_dist <- 10000  # meters

segment_buffers <- border_segments |>
  st_make_valid() |>
  st_buffer(dist = buffer_dist)

# Add yes/no column
pa_merge_tr <- pa_merge |>
  st_make_valid() |>
  mutate(
    transb = if_else(
      lengths(st_intersects(geometry, segment_buffers)) > 0,
      "yes",
      "no"
    )
  )

pa_merge_fil <- pa_merge_tr|>
  filter(transb == "yes")

#----------------------------------------------------------#
# save as shp 
#----------------------------------------------------------#

sf::st_write(pa_merge_tr,
             "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/HKH_wdpa_clean_IND_CHN_clip.shp",append=FALSE)


