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