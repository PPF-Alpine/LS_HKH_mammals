library(terra)
library(sf)
library(sf)
library(dplyr)
library(units)

# Load configuration file
source(here::here("R/00_Config_file.R"))

#----------------------------------------------------------#
# 0. load files  -----
#----------------------------------------------------------#

pa <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_pas_wdpa_clean.shp")

pa <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL.shp")


# Convert sf to terra vector
pa_vect <- vect(pa)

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

# Convert sf to terra vector
pa_vect <- vect(pa)

#----------------------------------------------------------#
# extract mean and median values for hfi biodv and clim within PAs 
#----------------------------------------------------------#
# Mean values
mean_vals <- terra::extract(
  layers,
  pa_vect,
  fun = mean,
  na.rm = TRUE
)

# Median values
median_vals <- terra::extract(
  layers,
  pa_vect,
  fun = median,
  na.rm = TRUE
)

# Rename columns
colnames(mean_vals)[-1] <- paste0(colnames(mean_vals)[-1], "_mean")
colnames(median_vals)[-1] <- paste0(colnames(median_vals)[-1], "_median")



# Combine with PA attributes
pa_stats <- pa |>
  bind_cols(
    mean_vals %>% select(-ID),
    median_vals %>% select(-ID)
  )

#----------------------------------------------------------#
# save pa stats  
#----------------------------------------------------------#
sf::st_write(pa_stats,
             "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_pas_wdpa_pa_stats.shp",append=FALSE)


# this is for all (including additional India and China PAs)
pa_stats_2d <- sf::st_zm(pa_stats, drop = TRUE, what = "ZM")

sf::st_write(
  pa_stats_2d,
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/ALL_HKH_pas_wdpa_pa_stats.gpkg",
  delete_dsn = TRUE
)
