# pkgs
library(terra)
library(tidyterra)
library(ggplot2)
library(patchwork)
library(sf)
library(dplyr)
library(grid)

source(here::here("R/00_Config_file.R"))


biodiv_imp <- rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_tertiles.tif")
)

clim_velocity_temp <- rast(
  file.path(data_storage_path, "Datasets/temp_velocity/velocity_temp_tertiles.tif")
)

hfi <- rast(
  file.path(data_storage_path, "Datasets/hfi/hfi_hkh_tertiles.tif")
)

layers <- c(
  biodiv_imp,
  hfi,
  clim_velocity_temp
)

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


# Load the original 10 km border buffers
border_segments <- sf::st_read(
  file.path(data_storage_path, "Datasets/GADM/segment_buffers_10_GADM.shp"),
  quiet = TRUE
) |>
  sf::st_transform(sf::st_crs(terra::crs(layers)))

segment_buffers_v <- terra::vect(border_segments)

# Extract the three tertiles and the raster cell number
vals <- terra::extract(
  layers,
  segment_buffers_v,
  cells = TRUE,
  touches = FALSE,
  small = FALSE
)

head(vals)
# Mark cells whose centres fall within any protected or conserved area
pca_vector <- terra::project(
  terra::vect(pa),
  terra::crs(layers)
)

pca_raster <- terra::rasterize(
  pca_vector,
  layers[[1]],
  field = 1,
  background = 0,
  touches = FALSE
)


pca_values <- terra::values(pca_raster, mat = FALSE)
tertile_labels <- c("Low", "Medium", "High")

border_pa_cells <- vals |>
  filter(if_all(c(biodiversity, hfi, clim_velocity), ~ .x %in% 1:3)) |>
  distinct(cell, .keep_all = TRUE) |>
  mutate(
    protected = pca_values[cell],
    across(
      c(biodiversity, hfi, clim_velocity),
      ~ factor(.x, levels = 1:3, labels = tertile_labels)
    )
  )

# Observed coverage for each combination within high-biodiversity areas
coverage_high_biodiv <- border_pa_cells |>
  filter(biodiversity == "High") |>
  summarise(
    n_cells = n(),
    n_protected = sum(protected),
    pct_protected = 100 * mean(protected),
    .by = c(hfi, clim_velocity)
  ) |>
  arrange(hfi, clim_velocity)

coverage_high_biodiv

# Model protection across all border cells
m_pa <- glm(
  protected ~ biodiversity + hfi * clim_velocity,
  family = binomial(link = "logit"),
  data = border_pa_cells
)

summary(m_pa)


