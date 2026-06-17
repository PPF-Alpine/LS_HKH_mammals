percent_top_cells_in_border <- function(r, border_v, top_pct = 0.05, metric_name) {
  
  # get raster cell values and xy
  r_df <- as.data.frame(r, cells = TRUE, xy = TRUE, na.rm = TRUE)
  names(r_df)[names(r_df) == names(r)] <- "value"
  
  # threshold for top values
  threshold <- quantile(r_df$value, probs = 1 - top_pct, na.rm = TRUE)
  
  top_cells <- r_df |>
    filter(value >= threshold)
  
  # raster with top cells = 1
  top_r <- r
  values(top_r) <- NA
  values(top_r)[top_cells$cell] <- 1
  
  # extract top-cell raster inside border
  inside <- terra::extract(top_r, border_v)
  
  n_top_total <- nrow(top_cells)
  n_top_border <- sum(!is.na(inside[, 2]))
  
  tibble(
    metric = metric_name,
    top_percent_threshold = top_pct * 100,
    threshold_value = threshold,
    n_top_cells_total = n_top_total,
    n_top_cells_in_border = n_top_border,
    percent_top_cells_in_border = 100 * n_top_border / n_top_total
  )
}