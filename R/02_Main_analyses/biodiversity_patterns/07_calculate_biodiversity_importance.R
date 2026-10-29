# pkgs
library(terra)        
library(tidyterra)    
library(ggplot2)
library(patchwork)    # to arrange plots
library(sf)

#---------------------------------------------#
# load files
#---------------------------------------------#
source(here::here("R/00_Config_file.R"))

# community uniqueness
# richness of species of conservation concertn
# geographical range restriction 
# HKH endemism 

# rescale each metric from 0-1 and assign equal weight in composite biodiversity importance

# species_richness_total<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/total_species_richness.tif"))
elev_range <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/elev_weighted.tif"))
smallest_range <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"))
smallest_range_log <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/log_geo_weighted.tif"))
HKH_only <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"))
uniqueness <- rast(paste0(data_storage_path, "Output/uniqueness/r_lcbd_HKH_new.tif"))
thr_ric <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/global_threathened_species_richness.tif"))


#---------------------------------------------#
# Align rasters 
#---------------------------------------------#
# use one raster as template
template <- elev_range

# align rasters
smallest_range <- resample(smallest_range, template)
smallest_range_log <- resample(smallest_range_log, template)
HKH_only <- resample(HKH_only, template)
uniqueness <- resample(uniqueness, template)
thr_ric <- resample(thr_ric, template)


#---------------------------------------------#
# rescale each metrics from 0-1 
#---------------------------------------------#
# scale 0-1
scale_01 <- function(r) {
  (r - global(r, "min", na.rm = TRUE)[1,1]) /
    (global(r, "max", na.rm = TRUE)[1,1] -
       global(r, "min", na.rm = TRUE)[1,1])
}

elev_01 <- scale_01(elev_range)
geo_01  <- scale_01(smallest_range)
geo_log_01  <- scale_01(smallest_range_log)
hkh_01  <- scale_01(HKH_only)
uniq_01 <- scale_01(uniqueness)
thr_01 <- scale_01(thr_ric)

plot(geo_log_01)

# HKH mask
mask_hkh <- !is.na(HKH_only)

# replace NA with 0 only inside HKH
elev_01 <- ifel(mask_hkh & is.na(elev_01), 0, elev_01)
geo_01  <- ifel(mask_hkh & is.na(geo_01), 0, geo_01)
geo_log_01  <- ifel(mask_hkh & is.na(geo_01), 0, geo_01)
hkh_01  <- ifel(mask_hkh & is.na(hkh_01), 0, hkh_01)
uniq_01 <- ifel(mask_hkh & is.na(uniq_01), 0, uniq_01)
thr_01 <- ifel(mask_hkh & is.na(thr_01), 0, thr_01)

plot(geo_01)

#---------------------------------------------#
# combine to one composite biodiversity importance map
#---------------------------------------------#
# equal-weights for each metric

biodiv_importance <- (
  thr_01 +
    geo_01 +
    hkh_01 +
    uniq_01
) / 4

#---------------------------------------------------#
# assess spatial autocorrelation betweenn the metrics
#------------------------------------------------------#

# 🔁🔁🔁 follow up on this 
# !! 

# Stack the four components of the composite
metrics <- c(thr_01, geo_01, hkh_01, uniq_01)

names(metrics) <- c(
  "threatened_richness",
  "geo_restriction",
  "HKH_restriction",
  "uniqueness"
)

# Sample cells to keep the analysis manageable
set.seed(123)

metric_sample <- terra::spatSample(
  metrics,
  size = 5000,
  method = "random",
  na.rm = TRUE,
  xy = TRUE,
  as.df = TRUE
)

metric_names <- names(metrics)

# Ensure all metrics have valid values
metric_sample <- metric_sample[
  complete.cases(metric_sample[, metric_names]),
]

# Spearman correlations between metrics
cor_metrics <- cor(
  metric_sample[, metric_names],
  method = "spearman"
)

round(cor_metrics, 2)

# Visual inspection
pairs(
  metric_sample[, metric_names],
  pch = ".",
  upper.panel = NULL
)

#-----------------------------------------------------------#
# create tertiles high, medium, low biodiversity importance 
#------------------------------------------------------------#

# skewed (depending on the distribution)? transformation to even the data distribution before splitting into tertiles ?
# not needed
# reasoning 

# check tertiles 
quantile(
  terra::values(biodiv_importance),
  probs = c(0, 1/3, 2/3, 1),
  na.rm = TRUE
)

biodiv_class  <- classify_raster_3(biodiv_importance)

plot(biodiv_class)

#---------------------------------------------#
# save biodiversity importance map
#---------------------------------------------#
# keep outside HKH as NA
biodiv_importance <- mask(biodiv_importance, HKH_only)

plot(biodiv_importance)

# save output
writeRaster(
  biodiv_importance,
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_equal_weighted.tif"),
  overwrite = TRUE
)

# save tertiles 
writeRaster(
  biodiv_class,
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_tertiles.tif"),
  overwrite = TRUE
)

#---------------------------------------------#
# # save the scaled rasters 
#---------------------------------------------#
writeRaster(
  geo_log_01,
  file.path(data_storage_path, "Output/biodiv_dimensions/scaled_geo_log_01.tif"),
  overwrite = TRUE
)

writeRaster(
  geo_01,
  file.path(data_storage_path, "Output/biodiv_dimensions/scaled_geo_01.tif"),
  overwrite = TRUE
)


writeRaster(
  elev_01,
  file.path(data_storage_path, "Output/biodiv_dimensions/scaled_elev_01.tif"),
  overwrite = TRUE
)


writeRaster(
  hkh_01,
  file.path(data_storage_path, "Output/biodiv_dimensions/scaled_hkh_01.tif"),
  overwrite = TRUE
)

writeRaster(
  uniq_01,
  file.path(data_storage_path, "Output/biodiv_dimensions/scaled_uniq_01.tif"),
  overwrite = TRUE
)

writeRaster(
  thr_01,
  file.path(data_storage_path, "Output/biodiv_dimensions/scaled_thr_01.tif"),
  overwrite = TRUE
)
