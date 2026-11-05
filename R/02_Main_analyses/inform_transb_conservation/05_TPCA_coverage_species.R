# Load configuration file
source(here::here("R/00_Config_file.R"))

#----------------------------------------------------------#
# 0. load files  -----
#----------------------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_ANALYSES.xlsx")
)



# of globally threathened range what is average protected range 
# of the 30% small ranged species what is protecte range 
# of the hkh only = pct in hkh cells = 100 

species_list_filt <- species_list|>
  select(species,status_summary_global,status_code_global,elevational_range,pct_in_HKH_area,total_area_km2,protected_overlap_pct,border_overlap,seg_ids,transboundary)|>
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
  species_list_filt$elevational_range,
  probs = 0.30,
  na.rm = TRUE
)

small_ranged_30 <- species_list_filt |>
  filter(elevational_range <= elev_30_threshold)|>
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
# transboundary species 
#----------------------------------------------------------#

transb <- species_list_filt |>
  filter(transboundary %in% TRUE) |>
  select(species, protected_overlap_pct) |>
  distinct()


transb_summary <- transb |>
  summarise(
    n_species_with_data = n(),
    
    n_less_than_10pct = sum(protected_overlap_pct < 10),
    pct_less_than_10pct =
      100 * n_less_than_10pct / n_species_with_data,
    
    median_protected_range = median(protected_overlap_pct),
    mean_protected_range = mean(protected_overlap_pct)
  )

transb_summary

