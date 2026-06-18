classify_raster_3 <- function(r) {
  qs <- quantile(values(r), probs = c(1/3, 2/3), na.rm = TRUE)
  
  classify(
    r,
    rcl = matrix(
      c(
        -Inf, qs[1], 1,
        qs[1], qs[2], 2,
        qs[2], Inf, 3
      ),
      ncol = 3,
      byrow = TRUE
    )
  )
}


classify_vector_3 <- function(x) {
  qs <- quantile(x, probs = c(1/3, 2/3), na.rm = TRUE)
  
  case_when(
    x <= qs[1] ~ 1,
    x <= qs[2] ~ 2,
    x >  qs[2] ~ 3
  )
}