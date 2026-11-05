


library(mgcv)

#----------------------------------------------------------#
# Load tertile rasters
#----------------------------------------------------------#

biodiv <- rast(
  file.path(
    data_storage_path,
    "Output/biodiv_dimensions/biodiv_importance_equal_weighted.tif"
  )
)

hfi <- rast(
  file.path(
    data_storage_path,
    "Datasets/hfi/hfi_hkh_resample.tif"
  )
)

temp <- rast(
  file.path(
    data_storage_path,
    "Datasets/temp_velocity/clim_velocity_temp_res.tif"
  )
)

# Continuous data: use bilinear interpolation
if (terra::same.crs(hfi, biodiv)) {
  hfi <- resample(hfi, biodiv, method = "bilinear")
} else {
  hfi <- project(hfi, biodiv, method = "bilinear")
}

if (terra::same.crs(temp, biodiv)) {
  temp <- resample(temp, biodiv, method = "bilinear")
} else {
  temp <- project(temp, biodiv, method = "bilinear")
}

# Check alignment
compareGeom(biodiv, hfi, temp, stopOnError = TRUE)

layers <- c(biodiv, hfi, temp)

names(layers) <- c(
  "biodiversity",
  "hfi",
  "clim_velocity"
)


pa <- st_read(
  file.path(
    data_storage_path,
    "Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL_clean.shp"
  ),
  quiet = TRUE
)


border_buffers <- st_read(
  file.path(
    data_storage_path,
    "Datasets/GADM/segment_buffers_10_GADM.shp"
  ),
  quiet = TRUE
)



#----------------------------------------------------------#
# Align polygons with the raster CRS
#----------------------------------------------------------#

pa <- pa |>
  st_transform(crs = terra::crs(layers)) |>
  st_make_valid()

border_buffers <- border_buffers |>
  st_transform(crs = terra::crs(layers)) |>
  st_make_valid()

#----------------------------------------------------------#
# Rasterise protection and border membership
#----------------------------------------------------------#
# 1 = inside; 0 = outside
# Overlapping polygons do not duplicate cells

protection_mask <- rasterize(
  vect(pa),
  layers[[1]],
  field = 1,
  background = 0,
  touches = FALSE
)

border_mask <- rasterize(
  vect(border_buffers),
  layers[[1]],
  field = 1,
  background = 0,
  touches = FALSE
)

#----------------------------------------------------------#
# Combine and extract border cells
#----------------------------------------------------------#

analysis_layers <- c(
  layers,
  protection_mask,
  border_mask
)

names(analysis_layers) <- c(
  "biodiversity",
  "hfi",
  "clim_velocity",
  "protection",
  "border"
)

border_df <- as.data.frame(
  analysis_layers,
  cells = TRUE,
  xy = TRUE,
  na.rm = TRUE
) |>
  filter(border == 1) |>
  select(-border)

# Check original values: should be 0 and 1
table(border_df$protection, useNA = "ifany")

border_df <- border_df |>
  mutate(
    protection = factor(
      protection,
      levels = c(0, 1),
      labels = c("Unprotected", "Protected")
    )
  )

count(border_df, protection)




# Separate nonlinear associations
m_additive <- bam(
  biodiversity ~
    protection +
    s(hfi, k = 6) +
    s(clim_velocity, k = 6),
  data = border_df,
  method = "fREML",
  discrete = TRUE
)

# Add an interaction between the two pressures
m_interaction <- bam(
  biodiversity ~
    protection +
    s(hfi, k = 6) +
    s(clim_velocity, k = 6) +
    ti(hfi, clim_velocity, k = c(6, 6)),
  data = border_df,
  method = "fREML",
  discrete = TRUE
)

# Allow pressure relationships to differ by protection status
m_protection <- bam(
  biodiversity ~
    protection +
    s(hfi, by = protection, k = 6) +
    s(clim_velocity, by = protection, k = 6),
  data = border_df,
  method = "fREML",
  discrete = TRUE
)


# Model results: coefficients, smooth terms and deviance explained
summary(m_additive)
summary(m_interaction)
summary(m_protection)

# Diagnostics, including whether k is sufficient
mgcv::gam.check(m_additive)
mgcv::gam.check(m_interaction)
mgcv::gam.check(m_protection)

# Plot the estimated relationships
plot(m_additive, pages = 1, shade = TRUE)
plot(m_interaction, pages = 1, shade = TRUE)
plot(m_protection, pages = 1, shade = TRUE)