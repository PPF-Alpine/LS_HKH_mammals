# pkgs
library(terra)
library(tidyterra)
library(ggplot2)
library(patchwork)
library(sf)
library(dplyr)
library(grid)

source(here::here("R/00_Config_file_HKH.R"))

#---------------------------------------------#
# load raster files
#---------------------------------------------#

species_richness_total<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/total_species_richness.tif"))
elev_range<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/elev_weighted.tif"))
smallest_range <-rast(paste0(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"))
HKH_only<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"))
uniqueness <- rast(paste0(data_storage_path, "Output/uniqueness/r_lcbd_HKH_new.tif"))
log_smallest_range <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/log_geo_weighted.tif"))

elev_range_scaled <- (elev_range - global(elev_range, "min", na.rm = TRUE)[1,1]) /
  (global(elev_range, "max", na.rm = TRUE)[1,1] -
     global(elev_range, "min", na.rm = TRUE)[1,1])

smallest_range_log_scaled <- (log_smallest_range - global(log_smallest_range, "min", na.rm = TRUE)[1,1]) /
  (global(log_smallest_range, "max", na.rm = TRUE)[1,1] -
     global(log_smallest_range, "min", na.rm = TRUE)[1,1])

HKH_only_scaled <- (HKH_only - global(HKH_only, "min", na.rm = TRUE)[1,1]) /
  (global(HKH_only, "max", na.rm = TRUE)[1,1] -
     global(HKH_only, "min", na.rm = TRUE)[1,1])

uniquness_scaled <- (uniqueness - global(uniqueness, "min", na.rm = TRUE)[1,1]) /
  (global(uniqueness, "max", na.rm = TRUE)[1,1] -
     global(uniqueness, "min", na.rm = TRUE)[1,1])

crs(species_richness_total)

#----------------------------------------------------------#
#get border   
#----------------------------------------------------------#
border_segments <- sf::st_read(paste0(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs.shp"))
# project borders to a metric CRS
border_segments_m <- st_transform(border_segments, 8857) # Equal Earth, meters

# create 10 km buffer
segment_buffers_m <- st_buffer(border_segments_m, dist = 10000)

# union buffers
border_poly_m <- segment_buffers_m |>
  st_make_valid() |>
  st_union()

# transform back to raster CRS
border_poly <- st_transform(border_poly_m, crs(species_richness_total))

# convert to terra vector
border_v <- terra::vect(border_poly)
plot(border_v)
#----------------------------------------------------------#
# extract values within buffer  
#----------------------------------------------------------#
border_df <- bind_rows(
  extract_border_values(
    species_richness_total,
    "Species richness",
    border_v
  ),
  extract_border_values(
    elev_range_scaled,
    "Narrow elevational range",
    border_v
  ),
  extract_border_values(
    smallest_range_log_scaled,
    "Small geographic range (log)",
    border_v
  ),
  extract_border_values(
    HKH_only_scaled,
    "HKH endemics",
    border_v
  ),
  extract_border_values(
    uniquness_scaled,
    "Uniqueness",
    border_v
  )
)

#----------------------------------------------------------#
# extract values across full HKH  
#----------------------------------------------------------#

full_df <- bind_rows(
  extract_raster_values(
    species_richness_total,
    "Species richness",
    "Full HKH"
  ),
  extract_raster_values(
    elev_range_scaled,
    "Narrow elevational range",
    "Full HKH"
  ),
  extract_raster_values(
    smallest_range_log_scaled,
    "Small geographic range (log)",
    "Full HKH"
  ),
  extract_raster_values(
    HKH_only_scaled,
    "HKH endemics",
    "Full HKH"
  ),
  extract_raster_values(
    uniquness_scaled,
    "Uniqueness",
    "Full HKH"
  )
)
#----------------------------------------------------------#
# combine density plots for border vs non border region
#----------------------------------------------------------#
dens_df_region <- bind_rows(full_df, border_df) |>
  filter(is.finite(value)) |>
  mutate(
    region = factor(
      region,
      levels = c("Full HKH", "Border region")
    ),
    variable = factor(
      variable,
      levels = c(
        "Species richness",
        "Narrow elevational range",
        "Small geographic range (log)",
        "HKH endemics",
        "Uniqueness"
      )
    )
  )


hotspot_df <- dens_df_region |>
  group_by(variable) |>
  mutate(
    hotspot_5 = value >= quantile(value, 0.95, na.rm = TRUE)
  ) |>
  ungroup()

hotspot_df |>
  group_by(variable, region) |>
  summarise(
    prop_hotspot = mean(hotspot_5),
    n_cells = n(),
    .groups = "drop"
  )

tail_stats <- dens_df_region |>
  group_by(variable, region) |>
  summarise(
    q90 = quantile(value, 0.90),
    q95 = quantile(value, 0.95),
    q99 = quantile(value, 0.99),
    max = max(value),
    .groups = "drop"
  )

tail_stats
#----------------------------------------------------------#
# boxplots
#----------------------------------------------------------#
cols <- c(
  "Full HKH" = "#FDE725",
  "Border region" = "#21918C"
)

plot <- ggplot(
  dens_df_region,
  aes(x = region, y = value, fill = region)
) +
  geom_violin(
    alpha = 0.8,
    trim = TRUE,
    colour = NA
  ) +
  geom_boxplot(
    aes(colour = region),
    width = 0.15,
    outlier.shape = NA
  ) +
  stat_summary(
    fun = median,
    geom = "point",
    size = 2,
    colour = "darkgrey"
  ) +
  scale_fill_manual(values = cols) +
  scale_colour_manual(values = cols) +
  facet_wrap(
    ~variable,
    scales = "free_y",
    ncol = 3
  ) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    legend.position = "none",
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12),
    strip.text = element_text(size = 13)
  ) +
  labs(
    x = NULL,
    y = "Raster value"
  )

plot
#---------------------------------------------#
# save plot 
#---------------------------------------------#
ggsave(
  filename = paste0(
    data_storage_path,
    "Output/biodiv_dimensions/biodiv_patterns_boxplot_log.png"
  ),
  plot = plot,
  width = 12,
  height = 8,
  dpi = 300
)

#---------------------------------------------#
# SIGNIFICANCE between groups AND PLOT NON border regions.. 
#---------------------------------------------#

library(terra)
library(dplyr)
library(tidyr)
library(rstatix)

species_richness_total<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/total_species_richness.tif"))
elev_range<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/elev_weighted.tif"))
smallest_range <-rast(paste0(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"))
HKH_only<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"))
uniqueness <- rast(paste0(data_storage_path, "Output/uniqueness/r_lcbd_HKH_new.tif"))
log_smallest_range <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/log_geo_weighted.tif"))



elev_range_scaled <- (elev_range - global(elev_range, "min", na.rm = TRUE)[1,1]) /
  (global(elev_range, "max", na.rm = TRUE)[1,1] -
     global(elev_range, "min", na.rm = TRUE)[1,1])

smallest_range_log_scaled <- (log_smallest_range - global(log_smallest_range, "min", na.rm = TRUE)[1,1]) /
  (global(log_smallest_range, "max", na.rm = TRUE)[1,1] -
     global(log_smallest_range, "min", na.rm = TRUE)[1,1])

HKH_only_scaled <- (HKH_only - global(HKH_only, "min", na.rm = TRUE)[1,1]) /
  (global(HKH_only, "max", na.rm = TRUE)[1,1] -
     global(HKH_only, "min", na.rm = TRUE)[1,1])

uniquness_scaled <- (uniqueness - global(uniqueness, "min", na.rm = TRUE)[1,1]) /
  (global(uniqueness, "max", na.rm = TRUE)[1,1] -
     global(uniqueness, "min", na.rm = TRUE)[1,1])




# Combine metrics into one multilayer SpatRaster
metrics_rast <- c(
  species_richness_total,
  elev_range_scaled,
  smallest_range_log_scaled,
  HKH_only_scaled,
  uniquness_scaled
)

names(metrics_rast) <- c(
  "species_richness",
  "elev_range",
  "small_geo_range",
  "hkh_endemics",
  "uniqueness"
)


terra::compareGeom(
  species_richness_total,
  elev_range_scaled,
  smallest_range_log_scaled,
  HKH_only_scaled,
  uniquness_scaled,
  stopOnError = TRUE
)


border_region <- terra::vect(border_poly)

border_region <- terra::project(
  border_region,
  terra::crs(metrics_rast)
)

border_rast <- terra::mask(
  metrics_rast,
  border_region
)

nonborder_rast <- terra::mask(
  metrics_rast,
  border_region,
  inverse = TRUE
)

names(nonborder_rast) <- c(
  "species_richness",
  "elev_range",
  "small_geo_range",
  "hkh_endemics",
  "uniqueness"
)


set.seed(123)

border_sample <- terra::spatSample(
  border_rast,
  size = 10000,
  method = "random",
  na.rm = TRUE,
  values = TRUE,
  xy = TRUE,
  as.df = TRUE
)

nonborder_sample <- terra::spatSample(
  nonborder_rast,
  size = 10000,
  method = "random",
  na.rm = TRUE,
  values = TRUE,
  xy = TRUE,
  as.df = TRUE
)

border_sample$region <- "Border region"
nonborder_sample$region <- "Non-border region"

test_sample <- bind_rows(
  border_sample,
  nonborder_sample
) |>
  pivot_longer(
    cols = -c(x, y, region),
    names_to = "variable",
    values_to = "value"
  ) |>
  filter(!is.na(value)) |>
  mutate(
    region = factor(
      region,
      levels = c("Non-border region", "Border region")
    )
  )

test_sample |>
  count(variable, region)


test_results <- test_sample |>
  group_by(variable) |>
  wilcox_test(
    value ~ region,
    exact = FALSE
  ) |>
  adjust_pvalue(method = "BH") |>
  add_significance("p.adj")

effect_sizes <- test_sample |>
  group_by(variable) |>
  wilcox_effsize(
    value ~ region,
    ci = FALSE
  )


# Ensure plotting order and readable facet labels
plot_df <- test_sample |>
  mutate(
    region = factor(
      region,
      levels = c("Non-border region", "Border region")
    ),
    variable = recode(
      variable,
      species_richness = "Species richness",
      elev_range       = "Narrow elevational range",
      small_geo_range  = "Small geographic range (log)",
      hkh_endemics     = "HKH endemics",
      uniqueness       = "Uniqueness"
    )
  )

cols <- c(
  "Non-border region" = "#FDE725",
  "Border region"     = "#21918C"
)

plot <- ggplot(
  plot_df,
  aes(x = region, y = value, fill = region)
) +
  geom_violin(
    alpha = 0.8,
    trim = TRUE,
    colour = NA
  ) +
  geom_boxplot(
    aes(colour = region),
    width = 0.15,
    outlier.shape = NA,
    fill = "white"
  ) +
  stat_summary(
    fun = median,
    geom = "point",
    size = 2,
    colour = "black"
  ) +
  scale_fill_manual(values = cols) +
  scale_colour_manual(values = cols) +
  facet_wrap(
    ~variable,
    scales = "free_y",
    ncol = 3
  ) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    legend.position = "none",
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 11),
    strip.text = element_text(size = 13),
    strip.background = element_rect(
      fill = "grey95",
      colour = "grey70"
    )
  ) +
  labs(
    x = NULL,
    y = "Metric value"
  )

plot

#---------------------------------------------#
# save plot 
#---------------------------------------------#
ggsave(
  filename = paste0(
    data_storage_path,
    "MS_FIG_TABL/Figures/Suppl_5_biodiv_patterns_boxplots.png"
  ),
  plot = plot,
  width = 12,
  height = 8,
  dpi = 300
)

