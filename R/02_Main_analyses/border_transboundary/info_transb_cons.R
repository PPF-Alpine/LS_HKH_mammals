# ============================================================
# Information needs for transboundary conservation in the HKH
# ============================================================

library(tidyverse)
library(readxl)
library(sf)

# ------------------------------------------------------------
# 0. Load data
# ------------------------------------------------------------

species_list <- read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx"
  )
)

border_segments <- st_read(
  file.path(
    data_storage_path,
    "Output/transboundary/borders_segments_100_countrypairs.shp"
  )
)

hkh_boundary <- st_read(
  "~/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/HKH_boundary/HKH_boundary.shp"
)
plot(hkh_boundary)


biodiv_imp <- rast(
  file.path(data_storage_path, "Output/biodiv_dimensions/biodiv_importance_equal_weighted.tif")
)

pa <- sf::st_read(
  "C:/Users/losch5089/OneDrive - University of Bergen/Desktop/Manuscripts/Ch_2_HKH_mammals/Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL_clean.shp")
pa_proj <- st_transform(pa, 8857)

# ============================================================
# 1. WHAT IS SHARED?
# ============================================================

# All transboundary species
transb_species <- species_list |>
  filter(transboundary == "yes") |>
  distinct(species, .keep_all = TRUE)

# Number of transboundary species
n_transb_species <- n_distinct(transb_species$species)

n_transb_species


# ------------------------------------------------------------
# 1.1 How much of the HKH consists of border regions?
# ------------------------------------------------------------

# Use equal-area projection
border_segments_proj <- st_transform(border_segments, 8857)
hkh_boundary_proj    <- st_transform(hkh_boundary, 8857)

# Define border regions as areas within 10 km of an
# international border
buffer_dist <- 10000

border_buffer <- border_segments_proj |>
  st_buffer(dist = buffer_dist) |>
  st_union() |>
  st_intersection(st_union(hkh_boundary_proj))
plot(border_buffer)

# Areas in km2
border_area_km2 <- as.numeric(st_area(border_buffer)) / 1e6

hkh_area_km2 <- hkh_boundary_proj |>
  st_union() |>
  st_area() |>
  as.numeric() / 1e6

# Percentage of HKH within border regions
border_pct <- 100 * border_area_km2 / hkh_area_km2

border_area_km2
hkh_area_km2
border_pct


# ============================================================
# 2. WHICH TRANSBOUNDARY SPECIES REQUIRE ATTENTION?
# ============================================================

# ------------------------------------------------------------
# 2.1 Globally threatened transboundary species
# ------------------------------------------------------------

th_glob_border <- species_list |>
  filter(
    transboundary == "yes",
    status_summary_global == "threatened"
  ) |>
  select(
    species,
    status_code_global,
    transboundary,
    protected_overlap_pct
  ) |>
  distinct()


# ------------------------------------------------------------
# 2.2 Nationally threatened transboundary species
# ------------------------------------------------------------

th_nat_border <- species_list |>
  filter(
    transboundary == "yes",
    status_summary_national == "threatened"
  ) |>
  select(
    species,
    status_code_national,
    transboundary,
    protected_overlap_pct
  ) |>
  distinct()


# ------------------------------------------------------------
# 2.3 Globally Data Deficient transboundary species
# ------------------------------------------------------------

dd_glob_border <- species_list |>
  filter(
    transboundary == "yes",
    status_summary_global == "data deficient"
  ) |>
  select(
    species,
    status_code_global,
    transboundary,
    protected_overlap_pct
  ) |>
  distinct()


# ------------------------------------------------------------
# 2.4 Nationally unassessed / Data Deficient species
# ------------------------------------------------------------

dd_nat_border <- species_list |>
  filter(
    transboundary == "yes",
    status_summary_national == "NA"
  ) |>
  select(
    species,
    status_code_national,
    transboundary,
    protected_overlap_pct
  ) |>
  distinct()


# ============================================================
# 3. WHICH AREAS REQUIRE ATTENTION?
# ============================================================

# TODO:
# - biodiversity importance within border regions


# 1. Threshold for highest tertile across the full HKH
high_threshold <- quantile(
  values(biodiv_imp),
  probs = 2/3,
  na.rm = TRUE
)

# 2. Cells belonging to highest tertile
high_biodiv <- biodiv_imp >= high_threshold

# 3. Total number of highest-tertile cells in HKH
n_high_hkh <- global(high_biodiv, "sum", na.rm = TRUE)[1, 1]

# 4. Dissolve border regions to avoid counting overlaps
border_union <- aggregate(segment_buffers_v)

# Check CRS
crs(biodiv_imp)
crs(border_union)

# Project border regions to raster CRS
border_union <- project(
  border_union,
  crs(biodiv_imp)
)

# Mask
high_biodiv_border <- mask(
  high_biodiv,
  border_union
)
plot(high_biodiv_border)

# Count highest-tertile cells within border regions
n_high_border <- global(
  high_biodiv_border,
  "sum",
  na.rm = TRUE
)[1, 1]

# Percentage of all highest-tertile cells occurring in border regions
pct_high_border <- 100 * n_high_border / n_high_hkh

pct_high_border

plot(high_biodiv)
plot(border_union, add = TRUE)


# Total number of cells within border regions
n_border_cells <- global(
  !is.na(high_biodiv_border),
  "sum",
  na.rm = TRUE
)[1, 1]

# Percentage of border-region cells with high biodiversity importance
pct_high_biodiv_border <- 100 * n_high_border / n_border_cells

pct_high_biodiv_border
# ============================================================
# 4. HOW WELL ARE TRANSBOUNDARY PRIORITIES PROTECTED?
# ============================================================

# ------------------------------------------------------------
# 4.1 Protection of globally threatened transboundary species
# ------------------------------------------------------------

protection_summary_th_glob <- th_glob_border |>
  summarise(
    n_species        = n_distinct(species),
    mean_protected   = mean(protected_overlap_pct, na.rm = TRUE),
    median_protected = median(protected_overlap_pct, na.rm = TRUE),
    min_protected    = min(protected_overlap_pct, na.rm = TRUE),
    max_protected    = max(protected_overlap_pct, na.rm = TRUE)
  )

protection_summary_th_glob


# ------------------------------------------------------------
# 4.2 Number of poorly protected threatened species
# ------------------------------------------------------------

protection_gaps_th_glob <- th_glob_border |>
  summarise(
    n_species    = n_distinct(species),
    n_zero       = sum(protected_overlap_pct == 0, na.rm = TRUE),
    n_below_5    = sum(protected_overlap_pct < 5, na.rm = TRUE),
    n_below_10   = sum(protected_overlap_pct < 10, na.rm = TRUE),
    pct_below_5  = 100 * mean(protected_overlap_pct < 5, na.rm = TRUE),
    pct_below_10 = 100 * mean(protected_overlap_pct < 10, na.rm = TRUE)
  )

protection_gaps_th_glob


# ------------------------------------------------------------
# 4.3 Protection categories
# ------------------------------------------------------------

th_glob_border_plot <- th_glob_border |>
  mutate(
    protection = case_when(
      protected_overlap_pct == 0  ~ "0%",
      protected_overlap_pct < 5   ~ "<5%",
      protected_overlap_pct < 10  ~ "5–10%",
      protected_overlap_pct < 30  ~ "10–30%",
      TRUE                        ~ ">30%"
    ),
    protection = factor(
      protection,
      levels = c("0%", "<5%", "5–10%", "10–30%", ">30%")
    )
  ) |>
  count(protection)


# ------------------------------------------------------------
# 4.4 Plot protection gaps
# ------------------------------------------------------------

ggplot(
  th_glob_border_plot,
  aes(x = protection, y = n)
) +
  geom_col() +
  labs(
    x = "Range within protected areas",
    y = "Threatened transboundary species"
  ) +
  theme_classic()

# ============================================================
# 5. HOW WELL ARE TRANSBOUNDARY PRIORITIES PROTECTED? areas
# ============================================================

# ------------------------------------------------------------
# 5.1 Protection of border areas 
# ------------------------------------------------------------
# what proportion of HKH border regions and full HKH fall into PCAs

plot(pa$geometry)

# union pa polygons
pa_union <- pa_proj|>
  st_union()

# PA Areas in km2
pa_area_km2 <- as.numeric(st_area(pa_union)) / 1e6

# Percentage of HKH within border regions
pa_area_pct <- 100 * pa_area_km2 / hkh_area_km2


# border regions protected

# PA area within border regions
pa_border <- st_intersection(
  pa_union,
  border_buffer
)

plot(pa_border)

pa_border_area_km2 <- as.numeric(st_area(pa_border)) / 1e6

# Percentage of border regions protected
border_pct_protected <- 100 * pa_border_area_km2 / border_area_km2

# how much of high biodiversity importance is covered and where are the gaps 
# ------------------------------------------------------------
# Protection of high biodiversity areas within border regions
# ------------------------------------------------------------

# Make sure PA polygons have same CRS as raster
pa_raster_crs <- terra::project(
  vect(pa_union),
  crs(high_biodiv_border)
)

# Rasterize protected areas
pa_r <- rasterize(
  pa_raster_crs,
  high_biodiv_border,
  field = 1
)

# High biodiversity cells that are also protected
high_biodiv_protected <- mask(
  high_biodiv_border,
  pa_r
)

plot(high_biodiv_protected)

# Number of high biodiversity cells in border regions
n_high_border <- global(
  high_biodiv_border,
  "sum",
  na.rm = TRUE
)[1, 1]

# Number of these cells that are protected
n_high_border_protected <- global(
  high_biodiv_protected,
  "sum",
  na.rm = TRUE
)[1, 1]

# Percentage protected
pct_high_border_protected <- 
  100 * n_high_border_protected / n_high_border

pct_high_border_protected


# High biodiversity cells outside protected areas
high_biodiv_unprotected <- mask(
  high_biodiv_border,
  pa_r,
  inverse = TRUE
)

plot(high_biodiv_unprotected)
