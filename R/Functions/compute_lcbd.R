
# here single species dominate
compute_lcbd_sparse <- function(comm, grid_info) {
  
  richness <- Matrix::rowSums(comm)
  
  keep <- richness > 0
  
  comm <- comm[keep, , drop = FALSE]
  grid <- grid_info[keep, , drop = FALSE]
  richness <- richness[keep]
  
  # Hellinger transformation for sparse presence/absence matrix
  H <- Matrix::Diagonal(x = 1 / sqrt(richness)) %*% comm
  
  # centroid of transformed community matrix
  col_means <- Matrix::colMeans(H)
  
  # squared distance of each cell to centroid
  row_norm2 <- Matrix::rowSums(H^2)
  Hm <- as.numeric(H %*% col_means)
  mean_norm2 <- sum(col_means^2)
  
  row_ss <- row_norm2 - 2 * Hm + mean_norm2
  row_ss[row_ss < 0] <- 0
  
  LCBD <- row_ss / sum(row_ss)
  
  grid <- grid |>
    mutate(
      richness = as.numeric(richness),
      LCBD = as.numeric(LCBD),
      LCBD_pct = rank(LCBD, ties.method = "average") / length(LCBD),
      LCBD_hotspot_5 = LCBD_pct > 0.95,
      LCBD_hotspot_1 = LCBD_pct > 0.99
    )
  
  grid
}


# set threshold for minimum richness 
compute_lcbd_sparse_minric <- function(comm, grid_info, min_richness = 1) {
  
  richness <- Matrix::rowSums(comm)
  
  keep <- richness >= min_richness
  
  comm <- comm[keep, , drop = FALSE]
  grid <- grid_info[keep, , drop = FALSE]
  richness <- richness[keep]
  
  H <- Matrix::Diagonal(x = 1 / sqrt(richness)) %*% comm
  
  col_means <- Matrix::colMeans(H)
  
  row_norm2 <- Matrix::rowSums(H^2)
  Hm <- as.numeric(H %*% col_means)
  mean_norm2 <- sum(col_means^2)
  
  row_ss <- row_norm2 - 2 * Hm + mean_norm2
  row_ss[row_ss < 0] <- 0
  
  LCBD <- row_ss / sum(row_ss)
  
  grid |>
    mutate(
      richness = as.numeric(richness),
      LCBD = as.numeric(LCBD),
      LCBD_pct = rank(LCBD, ties.method = "average") / length(LCBD),
      LCBD_hotspot_5 = LCBD_pct > 0.95,
      LCBD_hotspot_1 = LCBD_pct > 0.99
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
