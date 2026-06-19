

#----------------------------------------------------------#
# load rasters 
#----------------------------------------------------------#

biodiv_imp <- rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_equal_weighted.tif")
)

clim_velocity_temp <- rast(
  file.path(data_storage_path, "Datasets/climate_shift/clim_velocity/clim_velocity_temp_capped.tif")
)

hfi <- rast(
  file.path(data_storage_path, "Datasets/hfi/hfi_hkh.tif")
)

border_segments <- sf::st_read(
  file.path(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp")
)

border_segments <- sf::st_transform(border_segments, crs(clim_velocity_temp))

buffer_stats <- readxl::read_xlsx(paste0(data_storage_path,"Output/priority_indices/dataframes/buffer_stats_border.xlsx"))|>
  rename(seg_id=ID)

#----------------------------------------------------------#
# resample 
#----------------------------------------------------------#
template <- clim_velocity_temp

biodiv_rs <- crop(biodiv_imp, template)
biodiv_rs <- resample(biodiv_rs, template, method = "bilinear")

hfi_rs <- crop(hfi, template)
hfi_rs <- resample(hfi_rs, template, method = "bilinear")

template[!is.na(template)] <- 1

hfi_rs[is.na(hfi_rs)] <- 0
hfi_rs <- mask(hfi_rs, template)

layers <- c(
  biodiv_rs,
  hfi_rs,
  clim_velocity_temp
)

names(layers) <- c(
  "biodiversity",
  "hfi",
  "clim_velocity"
)

#----------------------------------------------------------#
# plot settings  
#----------------------------------------------------------#

# for the border region map 
stat_to_plot <- "median"   # options: "mean", "median", "q90"
buffer_dist  <- 100000     # metres


bivar_cols <- c(
  "11" = "#e8e8e8",
  "12" = "#b8d6be",
  "13" = "#73ae80",
  "21" = "#dfb0d6",
  "22" = "#a5add3",
  "23" = "#5698b9",
  "31" = "#be64ac",
  "32" = "#8c62aa",
  "33" = "#3b4994"
)
#----------------------------------------------------------#
# classify into low medium and high 
#----------------------------------------------------------#
biodiv_class  <- classify_raster_3(biodiv_rs)
climate_class <- classify_raster_3(clim_velocity_temp)
hfi_class     <- classify_raster_3(hfi_rs)

#----------------------------------------------------------#
# make full region map 
#----------------------------------------------------------#

p_full_bio_clim <- make_full_region_map(
  biodiv_class,
  climate_class,
  border_segments
)

p_full_bio_hfi <- make_full_region_map(
  biodiv_class,
  hfi_class,
  border_segments
)

p_full_clim_hfi <- make_full_region_map(
  climate_class,
  hfi_class,
  border_segments
)

plot(p_full_bio_clim)
#----------------------------------------------------------#
# prep border region data 
#----------------------------------------------------------#

# join border segments with buffer stats
border_segments_stats <- border_segments|>
  left_join(buffer_stats,
            select(biodiversity_median,
                   hfi_median,
                   clim_velocity_median),
            by="seg_id")|>
  mutate(
    biodiversity  = .data[[paste0("biodiversity_", stat_to_plot)]],
    hfi           = .data[[paste0("hfi_", stat_to_plot)]],
    clim_velocity = .data[[paste0("clim_velocity_", stat_to_plot)]]
  ) |>
  filter(!is.na(biodiversity)) |>
  mutate(
    biodiv_class  = classify_vector_3(biodiversity),
    climate_class = classify_vector_3(clim_velocity),
    hfi_class     = classify_vector_3(hfi),
    
    bio_clim = factor(
      paste0(biodiv_class, climate_class),
      levels = names(bivar_cols)
    ),
    bio_hfi = factor(
      paste0(biodiv_class, hfi_class),
      levels = names(bivar_cols)
    ),
    clim_hfi = factor(
      paste0(climate_class, hfi_class),
      levels = names(bivar_cols)
    )
  )

#----------------------------------------------------------#
# make border region map 
#----------------------------------------------------------#

p_seg_bio_clim <- make_segment_map(border_segments_stats, "bio_clim")
p_seg_bio_hfi  <- make_segment_map(border_segments_stats, "bio_hfi")
p_seg_clim_hfi <- make_segment_map(border_segments_stats, "clim_hfi")

plot(p_seg_bio_clim)
#----------------------------------------------------------#
# combine both 
#----------------------------------------------------------#

# full region = left
# transboundary border regions = right
# each row has its own legend
#----------------------------------------------------------#

# legends 
legend_clim_hfi <- make_bivar_legend(
  xlab = "Human footprint",
  ylab = "Climate velocity")

legend_bio_clim <- make_bivar_legend(
  xlab = "Climate velocity",
  ylab = "Biodiversity")

legend_bio_hfi <- make_bivar_legend(
  xlab = "Human footprint",
  ylab = "Biodiversity")


# arrange rows 
row_clim_hfi <-
  (p_full_clim_hfi +
      labs(tag = "A") +
      theme(
        plot.tag = element_text(size = 20),
        plot.tag.position = c(0.02, 0.98))) +
  p_seg_clim_hfi +
  legend_clim_hfi +
  plot_layout(widths = c(1, 1, 0.22))

row_bio_clim <-
  (p_full_bio_clim +
      labs(tag = "B") +
      theme(
        plot.tag = element_text(size = 20),
        plot.tag.position = c(0.02, 0.98))) +
  p_seg_bio_clim +
  legend_bio_clim +
  plot_layout(widths = c(1, 1, 0.22))

row_bio_hfi <-
  (p_full_bio_hfi +
      labs(tag = "C") +
      theme(
        plot.tag = element_text(size = 20),
        plot.tag.position = c(0.02, 0.98))) +
  p_seg_bio_hfi +
  legend_bio_hfi +
  plot_layout(widths = c(1, 1, 0.22))


# combine all together
combined_all <-
  row_clim_hfi /
  row_bio_clim /
  row_bio_hfi +
  plot_layout(heights = c(1, 1, 1))


x11()
combined_all

#----------------------------------------------------------#
# SAVE FINAL FIGURE
#----------------------------------------------------------#

ggsave(
  filename = file.path(data_storage_path, "Output/priority_indices/bivariat_full_and_transboundary_new.jpeg"),
  plot = combined_all,
  width = 14,
  height = 15,
  dpi = 300
)
