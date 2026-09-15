#---------------------------------------------#
# read rasters 
#---------------------------------------------#

#"Output/biodiv_dimensions/geo_weighted.tif"))
#"Output/biodiv_dimensions/hkh_weighted.tif"))
#"Output/biodiv_dimensions/log_geo_weighted.tif"))


raster <- terra::rast(file.path(data_storage_path, "Output/biodiv_dimensions/geo_weighted.tif"))

threshold_90 <- as.numeric(terra::global(raster, 
                                         quantile, 
                                         probs = 0.90, 
                                         na.rm = TRUE)[1, 1])

elev_top10 <- terra::ifel(raster >= threshold_90, 
                          raster, NA_real_)



plot(elev_top10, 
     main = "Highest 10% of values", col = hcl.colors(100, "Inferno"))

