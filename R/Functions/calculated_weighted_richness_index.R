
calculate_weighted_index <- function(
    raster_files, template, species_weights, weight_col) {
  
  # One raster per species with weight in df
  inputs <- raster_files |>
    dplyr::filter(sciname %in% species_weights$species) |>
    dplyr::distinct(sciname, .keep_all = TRUE)
  
  if (nrow(inputs) == 0) stop("No matching species rasters.")
  
  # Zero inside HKH; NA outside
  out <- terra::ifel(is.na(template), NA, 0)
  
  for (i in seq_len(nrow(inputs))) {
    
    species_name <- inputs$sciname[i]
    
    message(
      "Processing ", i, "/", nrow(inputs),
      ": ", species_name
    )
    
    weight <- species_weights |>
      dplyr::filter(species == species_name) |>
      dplyr::pull({{ weight_col }}) |>
      unique()
    
    if (length(weight) != 1) {
      stop("Expected weight for: ", species_name)
    }
    
    if (is.na(weight) || !is.finite(weight) || weight < 0) {
      message("  Skipping. weight missing or invalid")
      next
    }
    
    # Zero weight contributes nothing
    if (weight == 0) next
    
    r <- terra::rast(inputs$file[i])
    
    if (terra::nlyr(r) != 1) {
      stop("Expected raster layer for: ", species_name)
    }
    
    if (!terra::same.crs(r, template)) {
      
      r <- terra::project(r, template, method = "near")
      
    } else if (!terra::compareGeom(
      r, template, stopOnError = FALSE
    )) {
      
      r <- terra::resample(r, template, method = "near")
    }
    
    # Presence = 1 absenceNA = 0
    presence <- terra::ifel(is.na(r), 0, r > 0)
    
    out <- out + presence * weight
  }
  
  out <- terra::mask(out, template)
  names(out) <- deparse(substitute(weight_col))
  
  out
}
