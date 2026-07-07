# Load configuration file
source(here::here("R/00_Config_file.R"))

library(sf)
library(terra)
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


plot(biodiv_imp)

#----------------------------------------------------------#
# Extract values
#----------------------------------------------------------#

set.seed(123)

n_sample <- 1000000

biodiv_vals <- spatSample(
  biodiv_imp,
  size = n_sample,
  method = "regular",
  na.rm = TRUE,
  values = TRUE
)[,1]



clim_vals <- spatSample(
  clim_velocity_temp,
  size = n_sample,
  method = "regular",
  na.rm = TRUE,
  values = TRUE
)[,1]



hfi_vals <- spatSample(
  hfi,
  size = n_sample,
  method = "regular",
  na.rm = TRUE,
  values = TRUE
)[,1]

#----------------------------------------------------------#
# dataframe
#----------------------------------------------------------#

dens_df <- bind_rows(
  tibble(value = biodiv_vals,
         variable = "Biodiversity importance"),
  tibble(value = clim_vals,
         variable = "Climate velocity"),
  tibble(value = hfi_vals,
         variable = "Human footprint")
)

dens_df_clean <- dens_df |>
  filter(is.finite(value))


#----------------------------------------------------------#
# extract within pas 
#----------------------------------------------------------#
pa <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_pas_wdpa_clean.shp")

pa <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_clip.shp")

pa_clean <- pa |>
  st_zm(drop = TRUE, what = "ZM") |>   # remove Z/M dimensions
  st_make_valid() |>                   # repair invalid polygons
  st_collection_extract("POLYGON")   

pa_clean <- sf::st_transform(pa_clean, crs(clim_velocity_temp))


pa_v <- terra::vect(pa_clean)

#----------------------------------------------------------#
# extract values within buffer  
#----------------------------------------------------------#
pa_df <- bind_rows(
  extract_pa_values(
    biodiv_imp,
    "Biodiversity importance",
    pa_v
  ),
  extract_pa_values(
    clim_velocity_temp,
    "Climate velocity",
    pa_v
  ),
  extract_pa_values(
    hfi,
    "Human footprint",
    pa_v
  )
)

# full region 
full_df <- bind_rows(
  tibble(
    value = biodiv_vals,
    variable = "Biodiversity importance",
    region = "Full HKH"
  ),
  tibble(
    value = clim_vals,
    variable = "Climate velocity",
    region = "Full HKH"
  ),
  tibble(
    value = hfi_vals,
    variable = "Human footprint",
    region = "Full HKH"
  )
)

#----------------------------------------------------------#
# extract values across full HKH  
#----------------------------------------------------------#

full_df <- bind_rows(
  extract_raster_values(
    biodiv_imp,
    "Biodiversity importance",
    "Full HKH"
  ),
  extract_raster_values(
    clim_velocity_temp,
    "Climate velocity",
    "Full HKH"
  ),
  extract_raster_values(
    hfi,
    "Human footprint",
    "Full HKH"
  )
)
#----------------------------------------------------------#
# combine density plots for border vs non border region
#----------------------------------------------------------#
dens_df_region <- bind_rows(full_df, pa_df) |>
  filter(is.finite(value)) |>
  mutate(
    region = factor(region, levels = c("Full HKH", "PA")),
    variable = factor(
      variable,
      levels = c(
        "Biodiversity importance",
        "Climate velocity",
        "Human footprint"
      )
    )
  )



#----------------------------------------------------------#
# boxplots
#----------------------------------------------------------#
cols <- c(
  "Full HKH" = "#d9d9d9",
  "PA" = "#be64ac"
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
  scale_fill_manual(values = cols) +
  scale_colour_manual(values = cols) +
  facet_wrap(
    ~variable,
    scales = "free_y",
    ncol = 3
  ) +
  stat_summary(
    fun = median,
    geom = "point",
    size = 2,
    colour = "darkgrey"
  )+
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
    "Output/pa/ALL_pas_vs_full_distr.png"
  ),
  plot = plot,
  width = 10,
  height = 5,
  dpi = 300
)

