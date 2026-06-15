extract_species_presence_sides <- function(rfile, border_sides_sf) {
  
  species_name <- basename(rfile) |>
    tools::file_path_sans_ext() |>
    stringr::str_remove("_elev_masked$") |>
    stringr::str_replace_all("_", " ")
  
  message("Processing: ", species_name)
  
  tryCatch({
    
    r <- terra::rast(rfile)
    
    # transform side polygons to raster CRS
    border_sides_r_crs <- sf::st_transform(border_sides_sf, terra::crs(r))
    border_sides_vect <- terra::vect(border_sides_r_crs)
    
    ex <- terra::extract(r, border_sides_vect, fun = max, na.rm = TRUE)
    
    tibble(
      seg_id = border_sides_sf$seg_id,
      country = border_sides_sf$country,
      side = border_sides_sf$side,
      species = species_name,
      presence = ex[[2]],
      status = "ok",
      error_message = NA_character_
    ) |>
      mutate(
        presence = ifelse(is.na(presence), 0, presence),
        presence = ifelse(presence > 0, 1, 0)
      )
    
  }, error = function(e) {
    
    message("ERROR for ", species_name, ": ", e$message)
    
    tibble(
      seg_id = border_sides_sf$seg_id,
      country = border_sides_sf$country,
      side = border_sides_sf$side,
      species = species_name,
      presence = NA_integer_,
      status = "error",
      error_message = e$message
    )
  })
}
