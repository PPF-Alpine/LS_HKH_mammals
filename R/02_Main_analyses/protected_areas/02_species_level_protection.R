# Load configuration file
source(here::here("R/00_Config_file.R"))

#----------------------------------------------------------#
# 0. load files  -----
#----------------------------------------------------------#

sp_pa<-readxl::read_xlsx(paste0(data_storage_path, "Output/pa/species_protected_area_overlap.xlsx"))|>
  select(species,protected_overlap_pct)

sp_pa<-readxl::read_xlsx(paste0(data_storage_path, "Output/pa/species_ALL_protected_area_overlap.xlsx"))|>
  select(species,protected_overlap_pct)

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/full_species_LS.xlsx")
)|>
  left_join(sp_pa,by="species")


border <- readxl::read_excel(
  file.path(data_storage_path, "Output/transboundary/border_species/presence_wide_border_segments_species.xlsx")
)



# of globally threathened range what is average protected range 
# of the 30% small ranged species what is protecte range 
# of the hkh only = pct in hkh cells = 100 

species_list_filt <- species_list|>
  select(species,status_summary_global,status_code_global,elev_range,pct_in_HKH_area,total_area_km2,protected_overlap_pct)|>
  distinct()

total_average <- species_list_filt |>
  dplyr::distinct(species, .keep_all = TRUE) |>
  summarise(
    n_species = n(),
    mean_protected_range = mean(protected_overlap_pct, na.rm = TRUE),
    median_protected_range = median(protected_overlap_pct, na.rm = TRUE),
    min_protected_range = min(protected_overlap_pct, na.rm = TRUE),
    max_protected_range = max(protected_overlap_pct, na.rm = TRUE)
  )

total_average

#----------------------------------------------------------#
# Globally threatened species:
# average protected range
#----------------------------------------------------------#

globally_threatened <- species_list_filt |>
  filter(status_summary_global== "threatened")|>
  distinct()

globally_threatened_summary <- globally_threatened |>
  summarise(
    n_species = n(),
    mean_protected_range = mean(protected_overlap_pct, na.rm = TRUE),
    median_protected_range = median(protected_overlap_pct, na.rm = TRUE),
    min_protected_range = min(protected_overlap_pct, na.rm = TRUE),
    max_protected_range = max(protected_overlap_pct, na.rm = TRUE)
  )

globally_threatened_summary


#----------------------------------------------------------#
# Small-ranged species:
# bottom 30% by elevational range
# average protected range
#----------------------------------------------------------#

elev_30_threshold <- quantile(
  species_list_filt$elev_range,
  probs = 0.30,
  na.rm = TRUE
)

small_ranged_30 <- species_list_filt |>
  filter(elev_range <= elev_30_threshold)|>
  distinct()

small_ranged_30_summary <- small_ranged_30 |>
  dplyr::distinct(species, .keep_all = TRUE) |>
  summarise(
    elev_30_threshold = elev_30_threshold,
    n_species = n(),
    mean_protected_range = mean(protected_overlap_pct, na.rm = TRUE),
    median_protected_range = median(protected_overlap_pct, na.rm = TRUE),
    min_protected_range = min(protected_overlap_pct, na.rm = TRUE),
    max_protected_range = max(protected_overlap_pct, na.rm = TRUE)
  )

small_ranged_30_summary

#----------------------------------------------------------#
# Small geogr ranged species:
# bottom 30% by elevational range
# average protected range
#----------------------------------------------------------#

geo_30_threshold <- quantile(
  species_list_filt$total_area_km2,
  probs = 0.30,
  na.rm = TRUE
)

small_g_ranged_30 <- species_list_filt |>
  filter(total_area_km2 <= geo_30_threshold)|>
  distinct()

small_g_ranged_30_summary <- small_g_ranged_30 |>
  dplyr::distinct(species, .keep_all = TRUE) |>
  summarise(
    geo_30_threshold = geo_30_threshold,
    n_species = n(),
    mean_protected_range = mean(protected_overlap_pct, na.rm = TRUE),
    median_protected_range = median(protected_overlap_pct, na.rm = TRUE),
    min_protected_range = min(protected_overlap_pct, na.rm = TRUE),
    max_protected_range = max(protected_overlap_pct, na.rm = TRUE)
  )

small_g_ranged_30_summary
#----------------------------------------------------------#
# HKH-only species:
# pct_in_HKH_area == 100
# average protected range
#----------------------------------------------------------#

hkh_only <- species_list_filt |>
  filter(pct_in_HKH_area == 100)|>
  distinct()

hkh_only_summary <- hkh_only |>
  summarise(
    n_species = n(),
    mean_protected_range = mean(protected_overlap_pct, na.rm = TRUE),
    median_protected_range = median(protected_overlap_pct, na.rm = TRUE),
    min_protected_range = min(protected_overlap_pct, na.rm = TRUE),
    max_protected_range = max(protected_overlap_pct, na.rm = TRUE)
  )

hkh_only_summary

#----------------------------------------------------------#
# border species 
#----------------------------------------------------------#
species_border_long <- border |>
  pivot_longer(
    cols = starts_with("border_id_"),
    names_to = "border_id",
    values_to = "presence"
  ) |>
  mutate(
    seg_id = as.integer(str_remove(border_id, "border_id_")),
    border = if_else(presence > 0, "yes", "no")
  ) |>
  filter(border == "yes") |>
  distinct(species, seg_id, border)

species_border <- species_border_long |>
  group_by(species) |>
  summarise(
    border = "yes",
    seg_ids = paste(sort(unique(seg_id)), collapse = ","),
    n_borders = n_distinct(seg_id),
    .groups = "drop"
  )

species_border_threat <- species_border|>
  left_join(species_list_filt,by="species")|>
  distinct()|>
  summarise(
    n_species = n(),
    mean_protected_range = mean(protected_overlap_pct, na.rm = TRUE),
    median_protected_range = median(protected_overlap_pct, na.rm = TRUE),
    min_protected_range = min(protected_overlap_pct, na.rm = TRUE),
    max_protected_range = max(protected_overlap_pct, na.rm = TRUE)
  )

  
species_border_threat


# no border
species_no_border <- border |>
  pivot_longer(
    cols = starts_with("border_id_"),
    names_to = "border_id",
    values_to = "presence"
  ) |>
  group_by(species) |>
  filter(all(presence == 0)) |>
  summarise(
    .groups = "drop"
  )

species_no_border <- border |>
  filter(if_all(starts_with("border_id_"), ~ .x == 0)) |>
  select(species)
