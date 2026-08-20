compare_border_values <- function(r, border_v, metric_name) {
  
  # project border polygon to raster CRS
  border_v_proj <- terra::project(
    border_v,
    terra::crs(r)
  )
  
  # raster indicating border cells
  border_r <- terra::rasterize(
    border_v_proj,
    r,
    field = 1
  )
  
  # values inside border
  r_border <- terra::mask(
    r,
    border_r
  )
  
  # values outside border
  r_nonborder <- terra::mask(
    r,
    border_r,
    inverse = TRUE
  )
  
  # extract values
  border_vals <- terra::values(r_border, na.rm = TRUE)[, 1]
  nonborder_vals <- terra::values(r_nonborder, na.rm = TRUE)[, 1]
  
  # summary
  tibble::tibble(
    metric = metric_name,
    region = c("Border", "Non-border"),
    n_cells = c(
      length(border_vals),
      length(nonborder_vals)
    ),
    mean = c(
      mean(border_vals),
      mean(nonborder_vals)
    ),
    median = c(
      median(border_vals),
      median(nonborder_vals)
    ),
    q25 = c(
      quantile(border_vals, 0.25),
      quantile(nonborder_vals, 0.25)
    ),
    q75 = c(
      quantile(border_vals, 0.75),
      quantile(nonborder_vals, 0.75)
    ),
    q95 = c(
      quantile(border_vals, 0.95),
      quantile(nonborder_vals, 0.95)
    )
  )
}
