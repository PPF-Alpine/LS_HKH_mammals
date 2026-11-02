
clim_velocity_temp_capped <- rast(paste0(data_storage_path,"Datasets/temp_velocity/clim_velocity_temp_capped.tif"))

png(
  filename = file.path(
    data_storage_path,
    "MS_FIG_TABL",
    "Figures",
    "Suppl_temp_velocity.png"
  ),
  width = 8,
  height = 5,
  units = "in",
  res = 300
)

plot(
  clim_velocity_temp_capped,
  breaks = c(0, 0.05, 0.1, 0.25, 0.5, 1, 5, Inf),
  col = hcl.colors(7, "Viridis"),
  main = "Temperature velocity (km/year)",
  plg = list(cex = 0.8)
)

dev.off()



hfi <- rast(paste0(data_storage_path,"Datasets/hfi/hfi_hkh_resample.tif"))

png(
  filename = file.path(
    data_storage_path,
    "MS_FIG_TABL",
    "Figures",
    "Suppl_hfi_raw.png"
  ),
  width = 8,
  height = 5,
  units = "in",
  res = 300
)

plot(
  hfi,
  col = hcl.colors(7, "Viridis"),
  main = "Human footprint index",
  plg = list(cex = 0.8)
)

dev.off()
