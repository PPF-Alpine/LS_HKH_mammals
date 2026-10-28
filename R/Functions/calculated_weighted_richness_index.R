#---------------------------------------------#
# calculated range weighted richness 
#---------------------------------------------#
calculate_weighted_index <- function(files_subset, template, species_weights, weight_col) {
  
  out <- template
  values(out) <- 0
  out <- mask(out, template)
  
  for (i in seq_along(files_subset)) {
    
    rfile <- files_subset[i]
    
    species_name <- basename(rfile) |>
      tools::file_path_sans_ext() |>
      str_remove("_elev_masked$") |>
      str_replace_all("_", " ")
    
    message("Processing ", i, "/", length(files_subset), ": ", species_name)
    
    weight <- species_weights |>
      filter(species == species_name) |>
      pull({{ weight_col }}) |>
      unique()
    
    if (length(weight) == 0) {
      message("  Skipping, no weight found")
      next
    }
    
    if (length(weight) > 1) {
      message("  Multiple weights found, using first")
      weight <- weight[1]
    }
    
    if (is.na(weight) || !is.finite(weight) || weight <= 0) {
      message("  Skipping, invalid weight: ", weight)
      next
    }
    
    r <- rast(rfile)
    
    if (!compareGeom(r, template, stopOnError = FALSE)) {
      r <- resample(r, template, method = "near")
    }
    
    presence <- r > 0
    presence <- mask(presence, template)
    presence[is.na(presence)] <- 0
    
    out <- out + presence * weight
  }
  
  out <- mask(out, template)
  names(out) <- deparse(substitute(weight_col))
  out
}


################## NEW FUNCTION


calculate_weighted_index <- function(
    raster_files, template, species_weights, weight_col) {
  
  # One raster per species with a matching weight record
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
      stop("Expected one weight for: ", species_name)
    }
    
    if (is.na(weight) || !is.finite(weight) || weight < 0) {
      message("  Skipping: missing or invalid weight")
      next
    }
    
    # Zero weight contributes nothing
    if (weight == 0) next
    
    r <- terra::rast(inputs$file[i])
    
    if (terra::nlyr(r) != 1) {
      stop("Expected one raster layer for: ", species_name)
    }
    
    if (!terra::same.crs(r, template)) {
      
      r <- terra::project(r, template, method = "near")
      
    } else if (!terra::compareGeom(
      r, template, stopOnError = FALSE
    )) {
      
      r <- terra::resample(r, template, method = "near")
    }
    
    # Presence = 1; absence/NA = 0
    presence <- terra::ifel(is.na(r), 0, r > 0)
    
    out <- out + presence * weight
  }
  
  out <- terra::mask(out, template)
  names(out) <- deparse(substitute(weight_col))
  
  out
}
