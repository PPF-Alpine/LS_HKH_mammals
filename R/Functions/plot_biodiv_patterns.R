plot_biodiv_patterns <- function(r, title, palette, scaled = TRUE) {
  
  scale_args <- list(
    limits = if (scaled) c(0, 1) else NULL,
    breaks = if (scaled) seq(0, 1, 0.25) else waiver(),
    na.value = "transparent",
    guide = guide_colorbar(title = NULL)
  )
  
  fill_scale <- if (length(palette) == 1) {
    do.call(
      scale_fill_distiller,
      c(list(palette = palette, direction = 1), scale_args)
    )
  } else {
    do.call(
      scale_fill_gradientn,
      c(list(colours = palette), scale_args)
    )
  }
  
  ggplot() +
    geom_spatraster(data = r) +
    fill_scale +
    theme_minimal(base_size = 12) +
    labs(title = title, fill = NULL) +
    theme(
      axis.title = element_blank(),
      axis.text  = element_blank(),
      axis.ticks = element_blank(),
      panel.grid = element_blank(),
      plot.title = element_text(hjust = 0.5),
      legend.position = "right"
    )
}
