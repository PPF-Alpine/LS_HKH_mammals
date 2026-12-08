
# follow up from 06 identify border species


#----------------------------------------------------------#
# split brder buffers into their two country sides
#----------------------------------------------------------#

countries_work <- countries_sf |>
  st_transform(st_crs(buffers)) |>
  st_make_valid() |>
  select(side_country = COUNTRY)

buffer_sides <- st_intersection(
  buffers |> select(seg_id, country_a, country_b),
  countries_work) |>
  mutate(
    side = case_when(
      side_country == country_a ~ "a",
      side_country == country_b ~ "b",
      TRUE ~ NA_character_
    )
  ) |>
  filter(!is.na(side), !st_is_empty(geometry)) |>
  group_by(seg_id, side) |>
  summarise(.groups = "drop")

#----------------------------------------------------------#
# check both sides if species are present
#----------------------------------------------------------#

candidates <- presence_long |>
  filter(presence) |>
  distinct(species, seg_id, country_a, country_b, country_pair)

across_border_results <- map_dfr(
  unique(candidates$species),
  function(sci) {
    
    message("Checking: ", sci)
    
    segments <- candidates |> filter(species == sci)
    
    sides <- buffer_sides |>
      filter(seg_id %in% segments$seg_id)
    
    r <- rast(raster_files$file[match(sci, raster_files$sciname)])
    
    sides <- st_transform(sides, terra::crs(r))
    
    # Sum presence-cell coverage on each side of border
    side_presence <- exactextractr::exact_extract(
      r > 0,
      sides,
      fun = "sum",
      progress = FALSE
    )
    
    side_results <- sides |>
      st_drop_geometry() |>
      mutate(present = side_presence > 0) |>
      select(seg_id, side, present)
    
    # keep both sides also if species is absent
    tidyr::expand_grid(
      seg_id = segments$seg_id,
      side = c("a", "b")
    ) |>
      left_join(side_results, by = c("seg_id", "side")) |>
      mutate(present = coalesce(present, FALSE)) |>
      tidyr::pivot_wider(
        names_from = side,
        values_from = present,
        names_prefix = "presence_country_"
      ) |>
      left_join(segments, by = "seg_id") |>
      mutate(
        across_border = presence_country_a & presence_country_b
      )
  }
)

species_across_border <- across_border_results |>
  filter(across_border) |>
  distinct(species) |>
  mutate(transboundary = TRUE) |>
  arrange(species)

species_across_border
nrow(species_across_border)

#----------------------------------------------------------#
# write csv
#----------------------------------------------------------#

readr::write_csv(species_across_border,
  file.path(out_dir, "transboundary_true.csv"))














