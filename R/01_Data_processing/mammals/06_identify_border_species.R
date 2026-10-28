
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
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx"
  )
) |>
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
  terra::vect(zones_r[zones_r$zone == "hkh", ])
)

#----------------------------------------------------------#
# Calculate presence and overlap for one species
#----------------------------------------------------------#

analyse_border_overlap <- function(fp, sci) {
  
  message("Processing: ", sci)
  
  r <- rast(fp)
  
  if (!terra::same.crs(r, reference_raster)) {
    stop("Different raster CRS for: ", sci)
  }
  
  stopifnot(nlyr(r) == 1)
  
  # Restrict processing to the HKH bounding rectangle
  r <- crop(r, hkh_extent)
  
  # Presence cells expressed as area in km²
  species_area <- ifel(
    r > 0,
    cellSize(r, unit = "km"),
    0
  )
  names(species_area) <- "area_km2"
  
  # Fractional cell coverage is included in the area sums
  overlap <- exactextractr::exact_extract(
    species_area,
    zones_r,
    fun = "sum",
    progress = FALSE,
    max_cells_in_memory = 3e6
  )
  
  areas <- setNames(overlap, zones_r$zone)
  
  hkh_area <- unname(areas["hkh"])
  border_area <- unname(areas["all_borders"])
  
  segment_areas <- unname(
    areas[paste0("segment_", buffer_info$seg_id)]
  )
  
  by_segment <- buffer_info |>
    mutate(
      species = sci,
      species_area_HKH_km2 = hkh_area,
      overlap_area_km2 = segment_areas,
      presence = overlap_area_km2 > 0,
      pct_HKH_range_in_segment = if (hkh_area > 0) {
        100 * overlap_area_km2 / hkh_area
      } else {
        NA_real_
      }
    )
  
  species_summary <- tibble(
    species = sci,
    species_area_HKH_km2 = hkh_area,
    overlap_area_borders_km2 = border_area,
    border = border_area > 0,
    pct_HKH_range_in_borders = if (hkh_area > 0) {
      100 * border_area / hkh_area
    } else {
      NA_real_
    },
    n_segments_present = sum(by_segment$presence)
  )
  
  list(
    by_segment = by_segment,
    species_summary = species_summary
  )
}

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

readr::write_csv(
  presence_long,
  file.path(out_dir, "species_by_border_segment.csv")
)

readr::write_csv(
  species_border_summary,
  file.path(out_dir, "species_border_summary.csv")
)

readr::write_csv(
  segment_summary,
  file.path(out_dir, "segment_summary.csv")
)


readr::write_csv(
  errors,
  file.path(out_dir, "species_border_errors.csv")
)




readr::write_csv(
  species_border_overview,
  file.path(out_dir, "species_border_overview.csv")
)




########################### OLD ################################


# test 
# files_subset <- files_subset[1:10]

presence_long <- purrr::map_dfr(
  files_subset,
  extract_species_presence,
  border_buffer_sf = border_buffer
)

presence_wide <- presence_long |>
  select(species, buffer_id, presence) |>
  pivot_wider(
    names_from = buffer_id,
    values_from = presence,
    names_prefix = "border_id_"
  )|>
  mutate(
    border = ifelse(
      rowSums(across(starts_with("border_id_"))) > 0,
      "yes",
      "no"
    )
  )


sum(presence_wide$border == "yes")

#---------------------------------------------#
# write to xlsx 
#---------------------------------------------#

writexl::write_xlsx(presence_wide,
                    (paste0(data_storage_path,"Output/transboundary/border_species/presence_wide_border_segments_species.xlsx")))


