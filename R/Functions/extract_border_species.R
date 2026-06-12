#---------------------------------------------#
# extract species present in border buffer 
#---------------------------------------------#
extract_species_presence <- function(rfile, border_buffer_sf) {
  
  species_name <- basename(rfile) |>
    tools::file_path_sans_ext() |>
    stringr::str_remove("_elev_masked$") |>
    stringr::str_replace_all("_", " ")
  
  message("Processing: ", species_name)
  
  tryCatch({
    
    r <- terra::rast(rfile)
    
    # transform buffer to raster CRS
    buffer_r_crs <- sf::st_transform(border_buffer_sf, terra::crs(r))
    buffer_vect  <- terra::vect(buffer_r_crs)
    
    ex <- terra::extract(r, buffer_vect, fun = max, na.rm = TRUE)
    
    tibble(
      buffer_id = seq_len(nrow(ex)),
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
      buffer_id = seq_len(nrow(border_buffer_sf)),
      species = species_name,
      presence = NA_integer_,
      status = "error",
      error_message = e$message
    )
  })
}
