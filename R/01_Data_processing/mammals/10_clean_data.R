library(tidyverse)
library(readxl)
library(janitor)


# ============================================================
# 1. Load supporting datasets
# ============================================================

# Protected area overlap
sp_pa <- readxl::read_xlsx(
  paste0(
    data_storage_path,
    "Output/pa/species_ALL_protected_area_overlap.xlsx"
  )
) |>
  select(
    species,
    protected_overlap_pct
  )


# Border occurrence
border <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/transboundary/border_species/presence_wide_border_segments_species.xlsx"
  )
)

transb <- readxl::read_excel(
  file.path(data_storage_path, "Output/transboundary/border_species/transboundary_species_segments.xlsx")
)


# ============================================================
# 2. Prepare master species list
# ============================================================

# Remove species list outside the HKH study region:
# "Nepal, India, Pakistan, Myanmar, Viet Nam, Thailand,
# Indonesia, Philippines (the), Singapore"

species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_updated.xlsx"
  )
) |>
  filter(
    is.na(countries_iso) |
      countries_iso !=
      "Nepal, India, Pakistan, Myanmar, Viet Nam, Thailand, Indonesia, Philippines (the), Singapore"
  ) |>
  arrange(species) |>
  mutate(
    species_id = sprintf("HKH_MAM_%03d", dense_rank(species))
  ) |>
  relocate(species_id, .before = 1) |>
  select(
    -Column1,
    -in_species_list,
    -in_endemism,
    -in_non_gmba,
    -notes,
    -min_elevation_himalaya,
    -max_elevation_himalaya,
    -min_elevation_tibetan_plateau,
    -max_elevation_tibetan_plateau,
    -min_elevation_balochistan_ranges,
    -max_elevation_balochistan_ranges,
    -min_elevation_hindu_kush,
    -max_elevation_hindu_kush,
    -min_elevation_karakoram,
    -max_elevation_karakoram,
    -total_cells,
    -hkh_cells,
    -elev_range
  ) |>
  rename(
    country_nat_ass = countries_iso
  ) |>
  mutate(
    average_min_elevation = as.numeric(average_min_elevation),
    average_max_elevation = as.numeric(average_max_elevation),
    elevational_range = average_max_elevation - average_min_elevation
  )


# ============================================================
# 3. Prepare border-species information
# ============================================================

species_border <- border |>
  mutate(
    border = if_else(
      if_any(starts_with("border_id_"), ~ .x > 0),
      "yes",
      "no"
    )
  ) |>
  select(
    species,
    border
  ) |>
  distinct()


# Quick overview
species_border |>
  count(border)

transb_species <- transb |>
  group_by(species) |>
  summarise(
    transboundary = if_else(
      any(transboundary == "yes", na.rm = TRUE),
      "yes",
      "no"
    ),
    .groups = "drop"
  )
# ============================================================
# 4. Join protected area and border information
# ============================================================

species_list_pa <- species_list |>
  left_join(
    sp_pa,
    by = "species"
  )


species_list_pa_border <- species_list_pa |>
  left_join(
    species_border,
    by = "species"
  )

species_list_pa_border_transb <-species_list_pa_border|>
  left_join(
    transb_species,
    by = "species"
  )
# ============================================================
# 5. Sanity checks
# ============================================================

species_list_pa_border_transb |>
  summarise(
    n_rows = n(),
    n_species = n_distinct(species),
    n_ids = n_distinct(species_id),
    n_border_yes = n_distinct(species[border == "yes"]),
    n_border_no = n_distinct(species[border == "no"]),
    n_transbborder_yes = n_distinct(species[transboundary == "yes"]),
    n_missing_pa = sum(is.na(protected_overlap_pct)),
    n_missing_border = sum(is.na(border))
  )


# ================================================================================
# 6. Save final dataset
# ============================================================

readr::write_csv(
  species_list_pa_border_transb,
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.csv"
  )
)

writexl::write_xlsx(
  species_list_pa_border_transb,
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx"
  )
)
