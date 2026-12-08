#----------------------------------------------------------#
# Calculate presence and overlap for one species
#----------------------------------------------------------#

analyse_border_overlap <- function(fp, sci) {
  
  message("Processing: ", sci)
  
  r <- rast(fp)
  
  if (!terra::same.crs(r, reference_raster)) {
    stop("Different raster CRS for: ", sci)
  }
  
  stopifnot(nlyr(r) == 1)
  
  # use hkhk bbox
  r <- crop(r, hkh_extent)
  
  #  area in km²
  species_area <- ifel(
    r > 0,
    cellSize(r, unit = "km"),
    0
  )
  names(species_area) <- "area_km2"
  
  # Fractional cell coverage is included in the area sums
  overlap <- exactextractr::exact_extract(
    species_area,
    zones_r,
    fun = "sum",
    progress = FALSE,
    max_cells_in_memory = 3e6
  )
  
  areas <- setNames(overlap, zones_r$zone)
  
  hkh_area <- unname(areas["hkh"])
  border_area <- unname(areas["all_borders"])
  
  segment_areas <- unname(
    areas[paste0("segment_", buffer_info$seg_id)]
  )
  
  by_segment <- buffer_info |>
    mutate(
      species = sci,
      species_area_HKH_km2 = hkh_area,
      overlap_area_km2 = segment_areas,
      presence = overlap_area_km2 > 0,
      pct_HKH_range_in_segment = if (hkh_area > 0) {
        100 * overlap_area_km2 / hkh_area
      } else {
        NA_real_
      }
    )
  
  species_summary <- tibble(
    species = sci,
    species_area_HKH_km2 = hkh_area,
    overlap_area_borders_km2 = border_area,
    border = border_area > 0,
    pct_HKH_range_in_borders = if (hkh_area > 0) {
      100 * border_area / hkh_area
    } else {
      NA_real_
    },
    n_segments_present = sum(by_segment$presence)
  )
  
  list(
    by_segment = by_segment,
    species_summary = species_summary
  )
}
