
#---------------------------------------------#
# identify border species 
#---------------------------------------------#

#
# install.packages("exactextractr") 

library(sf)
library(terra)
library(dplyr)
library(purrr)
library(stringr)
library(tibble)
library(exactextractr)

source(here::here("R/00_Config_file.R"))

#----------------------------------------------------------#
# segment buffers and HKH boundary
#----------------------------------------------------------#

buffers <- st_read(
  file.path(
    data_storage_path,
    "Datasets/GADM/segment_buffers_10_GADM.shp"
  )
) |>
  rename(
    country_a = contry_,
    country_b = cntry_b,
    country_pair = cntry_p,
    border_part_id = brdr_p_
  ) |>
  st_make_valid() |>
  select(seg_id, country_a, country_b, country_pair) |>
  group_by(seg_id, country_a, country_b, country_pair) |>
  summarise(.groups = "drop")

stopifnot(!anyDuplicated(buffers$seg_id))

hkh <- st_read(
  file.path(
    data_storage_path,
    "Datasets/HKH_boundary/HKH_Boundary.shp"
  )
) |>
  st_transform(st_crs(buffers)) |>
  st_make_valid() |>
  st_geometry() |>
  st_union()


#----------------------------------------------------------#
# clip buffers to HKH and prepare extraction polygons
#----------------------------------------------------------#

buffers <- st_intersection(buffers, hkh)
buffers <- buffers[!st_is_empty(buffers), ]

buffer_info <- st_drop_geometry(buffers)

# Combine overlapping buffers for the species-level total
border_union <- st_union(st_geometry(buffers))

zones <- bind_rows(
  st_sf(zone = "hkh", geometry = hkh),
  
  st_sf(zone = "all_borders", geometry = border_union),
  
  buffers |>
    mutate(zone = paste0("segment_", seg_id)) |>
    select(zone)
)

#----------------------------------------------------------#
# species list and rasters
#----------------------------------------------------------#

species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx")) |>
  rename(sciname = species)

files <- list.files(
  file.path(data_storage_path, "Datasets/species_list/rasterfiles"),
  pattern = "\\.tif$",
  full.names = TRUE,
  ignore.case = TRUE
)

raster_files <- tibble(
  file = files,
  sciname = basename(files) |>
    tools::file_path_sans_ext() |>
    str_extract("^[^_]+_[^_]+") |>
    str_replace_all("_", " ")
) |>
  filter(sciname %in% species_list$sciname) |>
  distinct(sciname, .keep_all = TRUE)

stopifnot(nrow(raster_files) > 0)

#----------------------------------------------------------#
#  extraction polygons 
#----------------------------------------------------------#

reference_raster <- rast(raster_files$file[1])

zones_r <- st_transform(zones, terra::crs(reference_raster))

hkh_extent <- terra::ext(
  terra::vect(zones_r[zones_r$zone == "hkh", ]))

#----------------------------------------------------------#
# test for one species
#----------------------------------------------------------#

system.time({
  test <- analyse_border_overlap(
    raster_files$file[1],
    raster_files$sciname[1]
  )
})

test$species_summary
test$by_segment |> filter(presence)

#----------------------------------------------------------#
# run all 
#----------------------------------------------------------#

results <- map2(
  raster_files$file,
  raster_files$sciname,
  safely(analyse_border_overlap)
)

errors <- map2_dfr(
  results,
  raster_files$sciname,
  function(x, sci) {
    if (is.null(x$error)) return(tibble())
    
    tibble(
      species = sci,
      error_message = conditionMessage(x$error)
    )
  }
)

successful <- results |>
  map("result") |>
  compact()

if (length(successful) == 0) {
  stop("No successful results. Inspect errors.")
}

presence_long <- map_dfr(successful, "by_segment")

species_border_summary <- map_dfr(successful, "species_summary")

errors

# Species occurring in at least one border buffer
species_border_summary |>
  filter(border)

segment_summary <- presence_long |>
  group_by(seg_id, country_a, country_b, country_pair) |>
  summarise(
    n_species = n_distinct(species[presence %in% TRUE]),
    species_present = paste(
      sort(unique(species[presence %in% TRUE])),
      collapse = "; "
    ),
    .groups = "drop"
  )

segment_summary

#----------------------------------------------------------#
# get a species in borders overview table 
#----------------------------------------------------------#

species_border_overview <- species_border |>
  group_by(species) |>
  summarise(
    border_overlap = any(presence %in% TRUE),
    
    seg_ids = paste(
      sort(unique(seg_id[presence %in% TRUE])),
      collapse = "; "
    ),
    
    country_pairs = paste(
      sort(unique(country_pair[presence %in% TRUE])),
      collapse = "; "
    ),
    
    .groups = "drop"
  ) |>
  left_join(
    species_border_summary |>
      select(species, pct_HKH_range_in_borders),
    by = "species"
  ) |>
  select(
    species,
    border_overlap,
    pct_HKH_range_in_borders,
    seg_ids,
    country_pairs
  )

species_border_overview

#----------------------------------------------------------#
# save
#----------------------------------------------------------#

out_dir <- file.path(data_storage_path, "Datasets/species_list/species_metadata")

readr::write_csv(presence_long,
  file.path(out_dir, "species_by_border_segment.csv"))

readr::write_csv(species_border_summary,
  file.path(out_dir, "species_border_summary.csv"))

readr::write_csv(
  segment_summary,
  file.path(out_dir, "segment_summary.csv"))


readr::write_csv(errors,
  file.path(out_dir, "species_border_errors.csv"))


readr::write_csv(
  species_border_overview,
  file.path(out_dir, "species_border_overview.csv"))



