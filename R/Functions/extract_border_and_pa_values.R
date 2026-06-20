extract_border_values <- function(r, variable_name, border_v) {
  border_v <- terra::project(border_v, terra::crs(r))
  
  r_border <- terra::crop(r, border_v)
  r_border <- terra::mask(r_border, border_v)
  
  vals <- terra::values(r_border, na.rm = TRUE)[, 1]
  
  tibble(
    value = vals,
    variable = variable_name,
    region = "Border region"
  )
}


# in PAs
extract_pa_values <- function(r, variable_name, pa_v) {
  
  pa_v <- terra::project(pa_v, terra::crs(r))
  
  r_pa <- terra::crop(r, pa_v)
  r_pa <- terra::mask(r_pa, pa_v)
  
  vals <- terra::values(r_pa, na.rm = TRUE)[, 1]
  
  tibble(
    value = vals,
    variable = variable_name,
    region = "PA"
  )
}



# full region
extract_raster_values <- function(r, variable_name, region_name) {
  vals <- terra::values(r, na.rm = TRUE)[, 1]
  
  tibble(
    value = vals,
    variable = variable_name,
    region = region_name
  )
}
