make_transboundary_map <- function(richness_df, border_segments_plot, tag_title = NULL) {
  
  ggplot() +
    geom_raster(
      data = richness_df,
      aes(x = x, y = y, fill = richness),
      alpha = 0.8
    ) +
    geom_sf(
      data = border_segments_plot,
      aes(linewidth = richness),
      color = "black",na.rm = TRUE
    ) +
    scale_linewidth(range = c(0.1, 3.5)) +
    scale_fill_viridis_c(
      option = "inferno",
      direction = -1,
      begin = 0.15,
      end = 0.95,
      na.value = "white",
      limits = c(0, 94),
      breaks = c(0, 25, 50, 75),
      name = "transboundary SR"
    )+
    guides(linewidth = "none") +
    coord_sf(crs = sf::st_crs(border_segments_plot)) +
    labs(title = tag_title) +
    theme_minimal() +
    theme(
      panel.grid = element_blank(),
      axis.title = element_blank(),
      axis.text = element_blank(),
      legend.text = element_text(size = 15),
      plot.title = element_text(size = 18, hjust = 0.5)
    )
}
