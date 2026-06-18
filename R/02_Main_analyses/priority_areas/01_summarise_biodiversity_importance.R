# pkgs
library(terra)        # you already use this
library(tidyterra)    # ggplot geoms for terra rasters
library(ggplot2)
library(patchwork)    # to arrange plots
library(sf)
#---------------------------------------------#
# load files
#---------------------------------------------#
source(here::here("R/00_Config_file.R"))


# species_richness_total<-rast(paste0(data_storage_path, "Output/biodiv_dimensions/total_species_richness.tif"))
elev_range <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/elev_weighted.tif"))
smallest_range <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"))
HKH_only <- rast(paste0(data_storage_path, "Output/biodiv_dimensions/hkh_weighted.tif"))
uniqueness <- rast(paste0(data_storage_path, "Output/uniqueness/r_lcbd_HKH_new.tif"))

# use one raster as template
template <- elev_range

# align rasters
smallest_range <- resample(smallest_range, template)
HKH_only <- resample(HKH_only, template)
uniqueness <- resample(uniqueness, template)

# scale 0-1
scale_01 <- function(r) {
  (r - global(r, "min", na.rm = TRUE)[1,1]) /
    (global(r, "max", na.rm = TRUE)[1,1] -
       global(r, "min", na.rm = TRUE)[1,1])
}

elev_01 <- scale_01(elev_range)
geo_01  <- scale_01(smallest_range)
hkh_01  <- scale_01(HKH_only)
uniq_01 <- scale_01(uniqueness)

# HKH mask
mask_hkh <- !is.na(HKH_only)

# replace NA with 0 only inside HKH
elev_01 <- ifel(mask_hkh & is.na(elev_01), 0, elev_01)
geo_01  <- ifel(mask_hkh & is.na(geo_01), 0, geo_01)
hkh_01  <- ifel(mask_hkh & is.na(hkh_01), 0, hkh_01)
uniq_01 <- ifel(mask_hkh & is.na(uniq_01), 0, uniq_01)

# equal-weight combination
biodiv_importance <- (
  elev_01 +
    geo_01 +
    hkh_01 +
    uniq_01
) / 4

# keep outside HKH as NA
biodiv_importance <- mask(biodiv_importance, HKH_only)

plot(biodiv_importance)

# save output
writeRaster(
  biodiv_importance,
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_equal_weighted.tif"),
  overwrite = TRUE
)

plot(biodiv_importance)
