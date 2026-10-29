#---------------------------------------------#
# read rasters 
#---------------------------------------------#

#"Output/biodiv_dimensions/geo_weighted.tif"))
#"Output/biodiv_dimensions/hkh_weighted.tif"))
#"Output/biodiv_dimensions/log_geo_weighted.tif"))


raster_geo <- terra::rast(file.path(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"))

threshold_90 <- as.numeric(terra::global(raster_geo, 
                                         quantile, 
                                         probs = 0.90, 
                                         na.rm = TRUE)[1, 1])

geo_top10 <- terra::ifel(raster_geo >= threshold_90, 
                         raster_geo, NA_real_)



plot(geo_top10, 
     main = "Highest 10% of values", col = hcl.colors(100, "Inferno"))



raster_elev <- terra::rast(file.path(data_storage_path, "Output/biodiv_dimensions/elev_weighted.tif"))

threshold_90 <- as.numeric(terra::global(raster_elev, 
                                         quantile, 
                                         probs = 0.90, 
                                         na.rm = TRUE)[1, 1])

elev_top10 <- terra::ifel(raster_elev >= threshold_90, 
                         raster_elev, NA_real_)



plot(elev_top10, 
     main = "Highest 10% of values", col = hcl.colors(100, "Inferno"))
