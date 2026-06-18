make_full_region_map <- function(r1_class, r2_class, border_segments) {
  
  bivar <- r1_class * 10 + r2_class
  
  bivar_df <- as.data.frame(bivar, xy = TRUE, na.rm = TRUE)
  names(bivar_df)[3] <- "class"
  
  bivar_df$class <- factor(
    bivar_df$class,
    levels = names(bivar_cols)
  )
  
  ggplot() +
    geom_tile(
      data = bivar_df,
      aes(x = x, y = y, fill = class)
    ) +
    geom_sf(
      data = border_segments,
      fill = NA,
      color = "white",
      linewidth = 0.35
    ) +
    scale_fill_manual(values = bivar_cols, guide = "none") +
    coord_sf() +
    theme_void()
}

make_segment_map <- function(border_segments_stats, class_col) {
  
  ggplot() +
    geom_sf(
      data = border_segments_stats,
      aes(color = .data[[class_col]]),
      linewidth = 1.5
    ) +
    scale_color_manual(values = bivar_cols, guide = "none") +
    theme_void()
}

make_bivar_legend <- function(xlab, ylab) {
  
  legend_df <- expand.grid(x = 1:3, y = 1:3)
  
  legend_df$class <- factor(
    c("11","12","13",
      "21","22","23",
      "31","32","33"),
    levels = names(bivar_cols)
  )
  
  ggplot(legend_df, aes(x, y, fill = class)) +
    geom_tile() +
    scale_fill_manual(values = bivar_cols, guide = "none") +
    scale_x_continuous(
      breaks = 1:3,
      labels = c("Low","Medium","High"),
      expand = c(0,0)
    ) +
    scale_y_continuous(
      breaks = 1:3,
      labels = c("Low","Medium","High"),
      expand = c(0,0)
    ) +
    labs(x = xlab, y = ylab) +
    coord_fixed() +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid = element_blank(),
      axis.title = element_text(size = 12),
      axis.text  = element_text(size = 12),
      plot.margin = margin(2,2,2,2)
    )
}
