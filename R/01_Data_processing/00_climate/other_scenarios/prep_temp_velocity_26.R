#----------------------------------------------------------#
# 1. Set up  -----
#----------------------------------------------------------#
library(here)
library(terra)

# Load configuration file
source(here::here("R/00_Config_file.R"))

library(terra)

#----------------------------------------------------------#
# load chelsa data and mountain range
#----------------------------------------------------------#

# temp
annual_temp <- rast(file.path(data_storage_path, "Datasets/temp_velocity/Chelsa/averaged_climate_time_series/CHELSA_bio1_1981-2010_V.2.1.tif"))

# this is averaged data for ssp85 2040-2070
annual_temp_ssp26 <- rast(file.path(data_storage_path, "Datasets/temp_velocity/Chelsa/averaged_climate_time_series/CHELSA_mpi-esm1-2-hr_ssp126_bio01_2041-2070_V.2.1.tif"))


# source HKH boundary
hkh_boundary <- sf::st_read(file.path(data_storage_path, "Datasets/HKH_boundary/HKH_Boundary.shp"))
# 
mountain_range <- hkh_boundary
mountain_range_name <- mountain_range$Mntn_rn

#----------------------------------------------------------#
#         crop and mask rasters by HKH boundary
#----------------------------------------------------------#

# Check raster alignment and match the boundary CRS.
compareGeom(annual_temp, annual_temp_ssp26, stopOnError = TRUE)

hkh <- project(vect(hkh_boundary), crs(annual_temp))

# Include a two-cell margin around the HKH.
e <- as.vector(ext(hkh))
margin <- 2 * res(annual_temp)

crop_extent <- ext(
  e[1] - margin[1],
  e[2] + margin[1],
  e[3] - margin[2],
  e[4] + margin[2]
)

annual_temp <- crop(annual_temp, crop_extent)
annual_temp_ssp26 <- crop(annual_temp_ssp26, crop_extent)

#----------------------------------------------------------#
#    temperature velocity
#----------------------------------------------------------#

# How far would a species need to move per year to keep the same temperature?
#
# temp velocity = temporal temperature change / spatial temperature gradient
#
# --> (°C / year) / (°C / km) = km / year


#----------------------------------------------------------#
#  Calculate temperature change from current to future
#----------------------------------------------------------#

# Future - current temperature
# Positive values = warming
# Negative values = cooling
temp_change <- annual_temp_ssp26 - annual_temp

global(temp_change, range, na.rm = TRUE)
plot(temp_change, main = "Temperature change")

#----------------------------------------------------------#
# convert temperature change to annual trend (°C / year)
#----------------------------------------------------------#

# Current midpoint: 1981–2010 = 1995.5
# Future midpoint 2070 -2041 = 2055.5
current_year <- 1995.5
future_year  <- 2055.5

years_diff <- future_year - current_year

# This gives warming rate in °C per year
temp_trend <- temp_change / years_diff

plot(temp_trend, main = "Temperature trend (°C/year)")


#----------------------------------------------------------#
# calculate spatial temperature gradient (°C / km)
#----------------------------------------------------------#

# The spatial gradient describes how quickly temperature changes across space.
#
# In mountains, temperature often changes quickly over short distances,
# so the spatial gradient is high.
#
# In flat areas, temperature changes slowly across space,
#  the spatial gradient is low.

# 3x 3 window is default in terrain function

slope_temp <- terrain(
  annual_temp,
  v = "slope",
  unit = "radians",
  neighbors = 8 #eight neighbours within  3 × 3 window; default setting in function (Horns algorithm)
)

# Convert slope  to temperature change per km.
# This gives the denominator of climate velocity: °C/km
temp_gradient_km <- tan(slope_temp) * 1000

temp_gradient_km <- mask(temp_gradient_km, hkh)
temp_change <- mask(temp_change, hkh)
temp_trend <- mask(temp_trend, hkh)

plot(temp_gradient_km, main = "Spatial temperature gradient (°C/km)")


#----------------------------------------------------------#
# dont divide by very small gradients
#----------------------------------------------------------#

# Climate velocity becomes unstable when  spatial gradient is very close to zero.
#
# Example:
# 0.03 °C/year / 0.00001 °C/km = extremely large velocity
#
# These  values are often artefacts from nearly flat climate surfaces.
#
# set a minimum gradient of 0.001 °C/km.
# This means that any gradient smaller than 0.001 is treated as 0.001.
#
#  avoids holes in the map and prevents unrealistically huge values.

temp_gradient_km[temp_gradient_km < 0.001] <- 0.001


#----------------------------------------------------------#
# 6. Calculate climate velocity
#----------------------------------------------------------#

# Climate velocity:
# (°C/year) / (°C/km) = km/year

clim_velocity_temp <- abs(temp_trend) / temp_gradient_km

# Remove infinite values if any remain
clim_velocity_temp[is.infinite(clim_velocity_temp)] <- NA


# resample to biodiv importance 
# HKH grid (30 arc-seconds); the same grid as the composite index, which
#   is made later from these layers
template <- rast(
  file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif")
)

# resample to biodiv importanct
clim_velocity_temp_crop <- crop(clim_velocity_temp, template)
clim_velocity_temp_res <- resample(clim_velocity_temp_crop, template, method = "bilinear")



#----------------------------------------------------------#
# create tertiles for temperature 
#----------------------------------------------------------#

# check tertiles 
quantile(
  terra::values(clim_velocity_temp),
  probs = c(0, 1/3, 2/3, 1),
  na.rm = TRUE
)

velocity_temp_class  <- classify_raster_3(clim_velocity_temp_res)

plot(velocity_temp_class)

#----------------------------------------------------------#
# cap extreme outliers for visualisation
#----------------------------------------------------------#

#cap values at the 99th percentile.
#prevents a few extreme cells from dominating.

q99 <- global(
  clim_velocity_temp_res,
  quantile,
  probs = 0.99,
  na.rm = TRUE
)[1, 1]

clim_velocity_temp_capped <- clamp(
  clim_velocity_temp_res,
  upper = q99
)

#----------------------------------------------------------#
# Plot results
#----------------------------------------------------------#

plot(
  clim_velocity_temp,
  main = "Temperature climate velocity (km/year)"
)

plot(
  clim_velocity_temp_capped,
  main = "Temperature climate velocity, capped at 99th percentile"
)

plot(
  temp_gradient_km,
  main = "Spatial temperature gradient after minimum threshold"
)

suppl_plot <- plot(
  clim_velocity_temp_capped,
  breaks = c(0, 0.05, 0.1, 0.25, 0.5, 1, 5, Inf),
  col = hcl.colors(7, "Viridis"),
  main = "Temperature velocity (km/year)"
)


#----------------------------------------------------------#
# save results as tif 
#----------------------------------------------------------#

writeRaster(
  clim_velocity_temp_capped,
  file.path(data_storage_path, "Datasets/temp_velocity/clim_velocity_temp_capped_ssp26.tif"),
  overwrite = TRUE
)

writeRaster(
  clim_velocity_temp_res,
  file.path(data_storage_path, "Datasets/temp_velocity/clim_velocity_temp_res_ssp26.tif"),
  overwrite = TRUE
)

writeRaster(
  velocity_temp_class,
  file.path(data_storage_path, "Datasets/temp_velocity/velocity_temp_tertiles_ssp26.tif"),
  overwrite = TRUE
)

