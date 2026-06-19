extract_border_values <- function(r, variable_name, buffers_v) {
  
  buffers_v <- terra::project(buffers_v, terra::crs(r))
  
  r_border <- terra::crop(r, buffers_v)
  r_border <- terra::mask(r_border, buffers_v)
  
  vals <- terra::values(r_border, na.rm = TRUE)[, 1]
  
  tibble(
    value = vals,
    variable = variable_name,
    region = "Border region"
  )
}


extract_pa_values <- function(r, variable_name, buffers_v) {
  
  buffers_v <- terra::project(buffers_v, terra::crs(r))
  
  r_border <- terra::crop(r, buffers_v)
  r_border <- terra::mask(r_border, buffers_v)
  
  vals <- terra::values(r_border, na.rm = TRUE)[, 1]
  
  tibble(
    value = vals,
    variable = variable_name,
    region = "PA"
  )
}
