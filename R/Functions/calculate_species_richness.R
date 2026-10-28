calculate_species_richness <- function(files_subset, template) {
  
  richness <- template
  values(richness) <- 0
  richness <- mask(richness, template)
  
  for (i in seq_along(files_subset)) {
    
    rfile <- files_subset[i]
    
    species_name <- basename(rfile) |>
      tools::file_path_sans_ext() |>
      str_remove("_elev_masked$") |>
      str_replace_all("_", " ")
    
    message("Processing ", i, "/", length(files_subset), ": ", species_name)
    
    r <- rast(rfile)
    
    # align to template if needed
    if (!compareGeom(r, template, stopOnError = FALSE)) {
      r <- resample(r, template, method = "near")
    }
    
    # presence / absence
    r_pa <- r > 0
    
    # keep only HKH area
    r_pa <- mask(r_pa, template)
    
    # replace NA with 0 for summing
    r_pa[is.na(r_pa)] <- 0
    
    richness <- richness + r_pa
  }
  
  richness <- mask(richness, template)
  names(richness) <- "species_richness"
  
  return(richness)
}


# NEW FUNCTION
calculate_species_richness <- function(files_subset, template) {
  
  # Zero inside HKH; NA outside
  richness <- terra::ifel(is.na(template), NA, 0)
  
  for (i in seq_along(files_subset)) {
    
    message(
      "Processing ", i, "/", length(files_subset),
      ": ", basename(files_subset[i])
    )
    
    r <- terra::rast(files_subset[i])
    
    if (terra::nlyr(r) != 1) {
      stop("Expected one raster layer: ", files_subset[i])
    }
    
    # Reproject if the CRS differs
    if (!terra::same.crs(r, template)) {
      
      r <- terra::project(r, template, method = "near")
      
      # Otherwise align resolution, extent and cell positions
    } else if (!terra::compareGeom(
      r, template, stopOnError = FALSE
    )) {
      
      r <- terra::resample(r, template, method = "near")
    }
    
    # Presence = 1; absence/NA = 0
    r_pa <- terra::ifel(is.na(r), 0, r > 0)
    
    richness <- richness + r_pa
  }
  
  richness <- terra::mask(richness, template)
  names(richness) <- "species_richness"
  
  richness
}
