

# get the raster data for HFI / Clim velocity in high biodiversity border areas

#----------------------------------------------------------#
# PRESSURES WITHIN HIGH-BIODIVERSITY BORDER SEGMENTS
#----------------------------------------------------------#

# load rasters
hfi <- rast(
  file.path(
    data_storage_path,
    "PATH/TO/human_footprint.tif"
  )
)

clim_vel <- rast(
  file.path(
    data_storage_path,
    "PATH/TO/climate_velocity.tif"
  )
)

biodiv_imp <- rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_equal_weighted.tif")
)

clim_vel <- rast(
  file.path(data_storage_path, "Datasets/climate_shift/clim_velocity/clim_velocity_temp_capped.tif")
)

hfi <- rast(
  file.path(data_storage_path, "Datasets/hfi/hfi_hkh.tif")
)
#----------------------------------------------------------#
# MATCH ALL RASTERS TO CLIMATE VELOCITY TEMPLATE
#----------------------------------------------------------#

template <- clim_vel

hfi_rs <- crop(hfi, template)
hfi_rs <- resample(
  hfi_rs,
  template,
  method = "bilinear"
)

biodiv_rs <- crop(biodiv_imp, template)
biodiv_rs <- resample(
  biodiv_rs,
  template,
  method = "bilinear"
)

#----------------------------------------------------------#
# 3. CALCULATE TERTILES ON MATCHED RASTERS
#----------------------------------------------------------#

hfi_q67 <- quantile(
  values(hfi_rs),
  probs = 2/3,
  na.rm = TRUE
)

clim_q67 <- quantile(
  values(template),
  probs = 2/3,
  na.rm = TRUE
)

biodiv_q67 <- quantile(
  values(biodiv_rs),
  probs = 2/3,
  na.rm = TRUE
)


#----------------------------------------------------------#
# 3. Keep pressure values ONLY where biodiversity
#    importance is in its highest tertile
#----------------------------------------------------------#

# full region 
high_hfi <- hfi_rs >= hfi_q67
high_clim <- template >= clim_q67
high_biodiv <- biodiv_rs >= biodiv_q67

plot(high_clim)
plot(high_hfi)

compareGeom(high_hfi, high_clim)
compareGeom(high_hfi, high_biodiv)

high_hfi_biodiv <- ifel(
  high_biodiv == 1,
  high_hfi,
  NA
)

high_clim_biodiv <- ifel(
  high_biodiv == 1,
  high_clim,
  NA
)

plot(high_clim_biodiv)


#----------------------------------------------------------#
# 4. Create individual 10-km buffers for each segment
#----------------------------------------------------------#

segment_buffers <- border |>
  st_transform(8857) |>
  st_buffer(dist = 10000) |>
  st_transform(
    st_crs(crs(biodiv_imp))
  )

segment_buffers_v <- vect(segment_buffers)


#----------------------------------------------------------#
# 5. Extract 0/1 values within each segment
#----------------------------------------------------------#

hfi_seg_vals <- terra::extract(
  high_hfi_biodiv,
  segment_buffers_v
)

clim_seg_vals <- terra::extract(
  high_clim_biodiv,
  segment_buffers_v
)

#----------------------------------------------------------#
# HFI: n and % of 0/1 cells per segment
#----------------------------------------------------------#

hfi_summary <- hfi_seg_vals |>
  rename(high_hfi = 2) |>
  filter(!is.na(high_hfi)) |>
  count(ID, high_hfi, name = "n_cells") |>
  group_by(ID) |>
  mutate(
    total_cells = sum(n_cells),
    pct_cells = n_cells / total_cells * 100
  ) |>
  ungroup()

#----------------------------------------------------------#
# CLIMATE VELOCITY: n and % of 0/1 cells per segment
#----------------------------------------------------------#

clim_summary <- clim_seg_vals |>
  rename(high_clim = 2) |>
  filter(!is.na(high_clim)) |>
  count(ID, high_clim, name = "n_cells") |>
  group_by(ID) |>
  mutate(
    total_cells = sum(n_cells),
    pct_cells = n_cells / total_cells * 100
  ) |>
  ungroup()

segment_info <- segment_buffers |>
  st_drop_geometry() |>
  select(seg_id, pair_id) |>
  distinct()


# HFI
hfi_summary <- hfi_summary |>
  mutate(
    seg_id = segment_buffers$seg_id[ID]
  ) |>
  left_join(
    segment_info,
    by = "seg_id"
  )


# climate velocity
clim_summary <- clim_summary |>
  mutate(
    seg_id = segment_buffers$seg_id[ID]
  ) |>
  left_join(
    segment_info,
    by = "seg_id"
  )

#----------------------------------------------------------#
# plot by country pair 
#----------------------------------------------------------#
#----------------------------------------------------------#
# keep % HIGH (= 1 / TRUE) for each segment
#----------------------------------------------------------#

hfi_high <- hfi_summary |>
  filter(high_hfi == 1) |>
  select(
    seg_id,
    pair_id,
    hfi_pct = pct_cells
  )

clim_high <- clim_summary |>
  filter(high_clim == 1) |>
  select(
    seg_id,
    pair_id,
    clim_pct = pct_cells
  )


#----------------------------------------------------------#
# combine HFI + climate velocity
#----------------------------------------------------------#

segment_pressure_df <- full_join(
  hfi_high,
  clim_high,
  by = c("seg_id", "pair_id")
) |>
  mutate(
    hfi_pct = replace_na(hfi_pct, 0),
    clim_pct = replace_na(clim_pct, 0)
  )

#----------------------------------------------------------#
# summarise by country pair
#----------------------------------------------------------#

country_pressure_df <- segment_pressure_df |>
  group_by(pair_id) |>
  summarise(
    hfi_pct = mean(hfi_pct, na.rm = TRUE),
    clim_pct = mean(clim_pct, na.rm = TRUE),
    .groups = "drop"
  )

country_pressure_long <- country_pressure_df |>
  pivot_longer(
    cols = c(hfi_pct, clim_pct),
    names_to = "pressure",
    values_to = "pct"
  ) |>
  mutate(
    pressure = recode(
      pressure,
      hfi_pct = "High human footprint",
      clim_pct = "High climate velocity"
    )
  )

#----------------------------------------------------------#
# function: pressure bar for one country pair
#----------------------------------------------------------#

make_pressure_bar <- function(pair) {
  
  df <- country_pressure_long |>
    filter(pair_id == pair) |>
    mutate(
      label = case_when(
        pressure == "High human footprint" ~ paste0(round(pct), "% HFI"),
        pressure == "High climate velocity" ~ paste0(round(pct), "% CV")
      )
    )
  
  ggplot(
    df,
    aes(
      x = pct,
      y = pressure,
      fill = pressure
    )
  ) +
    
    geom_col(
      width = 0.6
    ) +
    
    # percentage + pressure abbreviation
    geom_text(
      aes(label = label),
      hjust = -0.1,
      size = 2.5
    ) +
    
    scale_x_continuous(
      limits = c(0, 125),
      expand = c(0, 0)
    ) +
    
    scale_fill_manual(
      values = c(
        "High human footprint" = "darkgrey",
        "High climate velocity" = "black"
      )
    ) +
    
    labs(
      title = pair
    ) +
    
    theme_void() +
    
    theme(
      legend.position = "none",
      
      plot.title = element_text(
        size = 8,
        face = "bold",
        hjust = 0
      ),
      
      plot.background = element_rect(
        fill = "transparent",
        colour = NA
      ),
      
      panel.background = element_rect(
        fill = "transparent",
        colour = NA
      ),
      
      plot.margin = margin(2, 0, 0, 0)
    )
}

#----------------------------------------------------------#
# output folder
#----------------------------------------------------------#

out_dir <- file.path(
  data_storage_path,
  "Output/synthesis/bar_threats"
)

dir.create(
  out_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


#----------------------------------------------------------#
# save one plot per country pair
#----------------------------------------------------------#

for (pair in unique(country_pressure_long$pair_id)) {
  
  p <- make_pressure_bar(pair)
  
  # safe filename
  pair_file <- gsub(
    "[^A-Za-z0-9_-]",
    "_",
    pair
  )
  
  ggsave(
    filename = file.path(
      out_dir,
      paste0(pair_file, ".png")
    ),
    plot = p,
    width = 2,
    height = 0.45,
    dpi = 600,
    bg = "transparent"
  )
}
