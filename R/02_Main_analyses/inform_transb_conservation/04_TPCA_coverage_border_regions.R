library(terra)
library(sf)
library(dplyr)

source(here::here("R/00_Config_file_HKH.R"))

#----------------------------------------------------------#
# Load data
#----------------------------------------------------------#

pa <- st_read(
  file.path(
    data_storage_path,
    "Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL_clean.shp"
  ),
  quiet = TRUE
)

hkh_boundary <- st_read(
  file.path(
    data_storage_path,
    "Datasets/HKH_boundary/HKH_boundary.shp"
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

biodiv_tertiles <- rast(
  file.path(
    data_storage_path,
    "Output/biodiv_dimensions/biodiv_importance_tertiles.tif"
  )
)

hfi_tertiles <- rast(
  file.path(
    data_storage_path,
    "Datasets/hfi/hfi_hkh_tertiles.tif"
  )
)

climate_tertiles <- rast(
  file.path(
    data_storage_path,
    "Datasets/temp_velocity/velocity_temp_tertiles.tif"
  )
)

stopifnot(
  "pa_id" %in% names(pa),
  "transb" %in% names(pa),
  !anyNA(pa$pa_id)
)

#----------------------------------------------------------#
# Prepare polygons
#----------------------------------------------------------#
# Equal-area projection for area calculations

pa <- pa |>
  st_transform(6933) |>
  st_make_valid() |>
  st_collection_extract("POLYGON", warn = FALSE) |>
  mutate(
    is_tpca = tolower(trimws(as.character(transb))) == "yes"
  )

hkh_shape <- hkh_boundary |>
  st_transform(6933) |>
  st_make_valid() |>
  st_union()

# Dissolve overlapping buffers and clip to HKH
border_shape <- border_buffers |>
  st_transform(6933) |>
  st_make_valid() |>
  st_union() |>
  st_intersection(hkh_shape)

# Clip PCAs to HKH and retain polygons with positive area
pa_hkh <- st_intersection(pa, hkh_shape) |>
  st_collection_extract("POLYGON", warn = FALSE)

pa_hkh <- pa_hkh[
  !st_is_empty(pa_hkh) & as.numeric(st_area(pa_hkh)) > 0,
]

tpca_hkh <- pa_hkh |>
  filter(is_tpca %in% TRUE)

#----------------------------------------------------------#
# Number of PCAs in HKH and border regions
#----------------------------------------------------------#

# Interior overlap excludes sites that only touch the buffer
pa_in_border <- lengths(
  st_relate(pa_hkh, border_shape, pattern = "T********")
) > 0

tpca_in_border <- lengths(
  st_relate(tpca_hkh, border_shape, pattern = "T********")
) > 0

pa_counts <- tibble(
  designation = c("All PCAs", "Transboundary PCAs"),
  
  n_in_HKH = c(
    n_distinct(pa_hkh$pa_id),
    n_distinct(tpca_hkh$pa_id)
  ),
  
  n_in_border_regions = c(
    n_distinct(pa_hkh$pa_id[pa_in_border]),
    n_distinct(tpca_hkh$pa_id[tpca_in_border])
  )
) |>
  mutate(
    pct_sites_in_border_regions =
      100 * n_in_border_regions / na_if(n_in_HKH, 0)
  )

pa_counts

#----------------------------------------------------------#
# Protected area coverage
#----------------------------------------------------------#
pa_union <- st_union(st_geometry(pa_hkh))
tpca_union <- st_union(st_geometry(tpca_hkh))

pa_border <- st_intersection(pa_union, border_shape)
tpca_border <- st_intersection(tpca_union, border_shape)

hkh_area_km2 <- sum(as.numeric(st_area(hkh_shape))) / 1e6
border_area_km2 <- sum(as.numeric(st_area(border_shape))) / 1e6

area_coverage <- tibble(
  designation = c(
    "All PCAs", "All PCAs",
    "Transboundary PCAs", "Transboundary PCAs"
  ),
  
  region = c(
    "Full HKH", "Border regions",
    "Full HKH", "Border regions"
  ),
  
  region_area_km2 = c(
    hkh_area_km2, border_area_km2,
    hkh_area_km2, border_area_km2
  ),
  
  protected_area_km2 = c(
    sum(as.numeric(st_area(pa_union))) / 1e6,
    sum(as.numeric(st_area(pa_border))) / 1e6,
    sum(as.numeric(st_area(tpca_union))) / 1e6,
    sum(as.numeric(st_area(tpca_border))) / 1e6
  )
) |>
  mutate(
    pct_area_protected =
      100 * protected_area_km2 / region_area_km2
  )

area_coverage

#----------------------------------------------------------#
# Rasterise borders and protected areas
#----------------------------------------------------------#
# A cell counts as covered if its centre is inside a polygon.

template <- biodiv_tertiles
raster_crs <- terra::crs(template)

border_vect <- vect(
  st_transform(border_shape, crs = raster_crs)
)

pa_vect <- vect(
  st_transform(pa_hkh, crs = raster_crs)
)

border_mask <- rasterize(
  border_vect,
  template,
  field = 1,
  background = 0,
  touches = FALSE
)

pa_mask <- rasterize(
  pa_vect,
  template,
  field = 1,
  background = 0,
  touches = FALSE
)

# If no TPCAs are present, all cells receive 0
tpca_mask <- init(rast(template), 0)

if (nrow(tpca_hkh) > 0) {
  
  tpca_vect <- vect(
    st_transform(tpca_hkh, crs = raster_crs)
  )
  
  tpca_mask <- rasterize(
    tpca_vect,
    template,
    field = 1,
    background = 0,
    touches = FALSE
  )
}

#----------------------------------------------------------#
# Protection of high-biodiversity border cells
#----------------------------------------------------------#

cell_layers <- c(
  biodiv_tertiles,
  border_mask,
  pa_mask,
  tpca_mask
)

names(cell_layers) <- c(
  "biodiversity",
  "border",
  "pca",
  "tpca"
)

high_border_cells <- as.data.frame(
  cell_layers,
  na.rm = TRUE
) |>
  filter(
    border == 1,
    biodiversity == 3
  )

high_biodiv_border_coverage <- high_border_cells |>
  summarise(
    n_high_biodiv_border_cells = n(),
    
    n_covered_by_PCA = sum(pca == 1),
    pct_covered_by_PCA =
      100 * n_covered_by_PCA /
      na_if(n_high_biodiv_border_cells, 0L),
    
    n_covered_by_TPCA = sum(tpca == 1),
    pct_covered_by_TPCA =
      100 * n_covered_by_TPCA /
      na_if(n_high_biodiv_border_cells, 0L)
  )

high_biodiv_border_coverage

#----------------------------------------------------------#
# Protection of high temperature velocity and HF border cells
#----------------------------------------------------------#

compareGeom(
  biodiv_tertiles,
  hfi_tertiles,
  climate_tertiles,
  stopOnError = TRUE
)

pressure_layers <- c(
  hfi_tertiles,
  climate_tertiles,
  border_mask,
  pa_mask,
  tpca_mask
)

names(pressure_layers) <- c(
  "hfi",
  "temp_velocity",
  "border",
  "pca",
  "tpca"
)

# Retain missing pressure values here so each individual
# pressure can use all its available cells.
pressure_cells <- as.data.frame(
  pressure_layers,
  na.rm = FALSE
) |>
  filter(border == 1)

# Select cells for each pressure category
high_pressure_cells <- bind_rows(
  pressure_cells |>
    filter(hfi == 3) |>
    mutate(pressure = "High human footprint"),
  
  pressure_cells |>
    filter(temp_velocity == 3) |>
    mutate(pressure = "High temperature velocity"),
  
  pressure_cells |>
    filter(hfi == 3, temp_velocity == 3) |>
    mutate(pressure = "Both high")
)

# Summarise protection within each category
high_pressure_border_coverage <- high_pressure_cells |>
  group_by(pressure) |>
  summarise(
    n_high_border_cells = n(),
    
    n_covered_by_PCA = sum(pca == 1),
    pct_covered_by_PCA =
      100 * n_covered_by_PCA / n_high_border_cells,
    
    n_covered_by_TPCA = sum(tpca == 1),
    pct_covered_by_TPCA =
      100 * n_covered_by_TPCA / n_high_border_cells,
    
    .groups = "drop"
  )

high_pressure_border_coverage

#----------------------------------------------------------#
# Protection where biodiversity and both pressures are high
#----------------------------------------------------------#


overlap_layers <- c(
  biodiv_tertiles,
  hfi_tertiles,
  climate_tertiles,
  border_mask,
  pa_mask,
  tpca_mask
)

names(overlap_layers) <- c(
  "biodiversity",
  "hfi",
  "temp_velocity",
  "border",
  "pca",
  "tpca"
)

all_high_border_cells <- as.data.frame(
  overlap_layers,
  na.rm = TRUE
) |>
  filter(
    border == 1,
    biodiversity == 3,
    hfi == 3,
    temp_velocity == 3
  )

all_high_border_coverage <- all_high_border_cells |>
  summarise(
    n_all_high_border_cells = n(),
    
    n_covered_by_PCA = sum(pca == 1),
    pct_covered_by_PCA =
      100 * n_covered_by_PCA /
      na_if(n_all_high_border_cells, 0L),
    
    n_covered_by_TPCA = sum(tpca == 1),
    pct_covered_by_TPCA =
      100 * n_covered_by_TPCA /
      na_if(n_all_high_border_cells, 0L)
  )

all_high_border_coverage
