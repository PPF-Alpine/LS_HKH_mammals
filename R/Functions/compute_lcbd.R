
# here single species dominate

compute_lcbd_sparse <- function(comm, grid) {
  
  stopifnot(nrow(comm) == nrow(grid))
  
  richness <- Matrix::rowSums(comm)
  
  # comm should contain only occupied cells
  stopifnot(all(richness > 0))
  
  H <- Matrix::Diagonal(x = 1 / sqrt(richness)) %*% comm
  
  col_means <- Matrix::colMeans(H)
  
  row_norm2 <- Matrix::rowSums(H^2)
  Hm <- as.numeric(H %*% col_means)
  mean_norm2 <- sum(col_means^2)
  
  row_ss <- row_norm2 - 2 * Hm + mean_norm2
  row_ss[row_ss < 0] <- 0
  
  LCBD <- row_ss / sum(row_ss)
  
  grid |>
    dplyr::mutate(
      row_id = dplyr::row_number(),
      richness = as.numeric(richness),
      LCBD = as.numeric(LCBD),
      LCBD_pct = dplyr::percent_rank(LCBD),
      LCBD_hotspot_5 = LCBD_pct >= 0.95,
      LCBD_hotspot_1 = LCBD_pct >= 0.99
    )
}




# =========================================================
# helper to rasterize metrics
# =========================================================

make_metric_raster <- function(template, cell_ids, values_vec) {
  
  r <- terra::rast(template)
  terra::values(r) <- NA_real_
  
  vals <- terra::values(r)
  vals[cell_ids] <- values_vec
  terra::values(r) <- vals
  
  r
}
