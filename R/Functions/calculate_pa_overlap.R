calculate_pa_overlap <- function(rfile, pa_raster) {
  
  species_name <- basename(rfile) |>
    tools::file_path_sans_ext() |>
    str_remove("_elev_masked$") |>
    str_replace_all("_", " ")
  
  message("Processing: ", species_name)
  
  tryCatch({
    
    sp <- terra::rast(rfile)
    
    # make sure PA raster matches species raster
    if (!terra::compareGeom(sp, pa_raster, stopOnError = FALSE)) {
      pa_use <- terra::resample(pa_raster, sp, method = "near")
    } else {
      pa_use <- pa_raster
    }
    
    sp_presence <- sp > 0
    pa_presence <- pa_use == 1
    
    species_cells <- terra::global(sp_presence, "sum", na.rm = TRUE)[1, 1]
    protected_cells <- terra::global(sp_presence & pa_presence, "sum", na.rm = TRUE)[1, 1]
    
    tibble(
      species = species_name,
      species_cells = as.numeric(species_cells),
      protected_cells = as.numeric(protected_cells),
      protected_overlap_pct = ifelse(
        species_cells > 0,
        protected_cells / species_cells * 100,
        NA_real_
      ),
      protected_area_overlap = ifelse(protected_cells > 0, "yes", "no"),
      status = "ok",
      error_message = NA_character_
    )
    
  }, error = function(e) {
    
    message("ERROR for ", species_name, ": ", e$message)
    
    tibble(
      species = species_name,
      species_cells = NA_real_,
      protected_cells = NA_real_,
      protected_overlap_pct = NA_real_,
      protected_area_overlap = NA_character_,
      status = "error",
      error_message = e$message
    )
  })
}