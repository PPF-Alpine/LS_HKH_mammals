#----------------------------------------------------------#
#
#
#                 LS_HKH_mammals
#
#        Source all code for data processing steps         
#
#
#                  Lotta Schultz
#            (run order: Ondrej Mottl)
#                      2026
#
#----------------------------------------------------------#

# Sources all processing steps of 01_Data_processing in the order in
# which their inputs are made. Some steps were done by hand outside R;
# they are marked below, and their outputs must be in the data folder.


#----------------------------------------------------------#
# 1. Set up run -----
#----------------------------------------------------------#

rm(list = ls())

# Load configuration
source(here::here("R/00_Config_file.R"))

# Each script runs in its own environment, so that a script cannot use
#   objects that another script left behind; it must read its inputs
#   from the data folder
run_script <- function(...) {
  path_script <- here::here("R", ...)
  message("Running ", path_script)
  source(path_script, local = new.env())
}


#----------------------------------------------------------#
# 2. Run individual parts -----
#----------------------------------------------------------#

# Borders: GADM country borders of the eight HKH countries
#   Manual step between 01 and 02: pairwise_borders.shp was cleaned by hand
#   (ArcGIS) into Datasets/GADM/prelim/pairwise_borders_clean.shp
run_script("01_Data_processing", "00_borders", "01_source_borders_GADM_get_pairs.R")
run_script("01_Data_processing", "00_borders", "02_divide_GADM_border_segments.R")
run_script("01_Data_processing", "00_borders", "03_disputed_areas.R")

# Protected areas: WDPA download and cleaning
#   Manual step after 01_clean_PAs.R: the layer was cleaned in ArcGIS and
#   merged with the China and India datasets into
#   Datasets/protected_areas/PA_HKH/HKH_wdpa_clean_IND_CHN_FINAL_clean.shp,
#   the layer that all later scripts read
run_script("01_Data_processing", "00_protected_areas", "00_fetch_PA_wdpa.R")
run_script("01_Data_processing", "00_protected_areas", "01_clean_PAs.R")

# Climate velocity (SSP5-8.5, and SSP1-2.6 and SSP3-7.0 for the
#   Supplement) and human footprint, on the HKH grid of DEM_HKH.tif
run_script("01_Data_processing", "00_climate", "01_prepare_temp_velocity.R")
run_script(
  "01_Data_processing", "00_climate", "other_scenarios",
  "prep_temp_velocity_26.R"
)
run_script(
  "01_Data_processing", "00_climate", "other_scenarios",
  "prep_temp_velocity_37.R"
)
run_script("01_Data_processing", "00_human_footprint", "01_prepare_hfi_data.R")

# Mammal ranges: MDD download, refinement by elevation, overlaps with the
#   HKH, protected areas and border segments; 06 also flags the
#   transboundary species. 08 joins all to the species table of the
#   analyses (species_list_HKH_mammals_ANALYSES.xlsx), which starts from
#   the hand-made species_list_HKH_mammals_clean.xlsx
run_script(
  "01_Data_processing", "01_mammals_distributions",
  "02_source_distribution_ranges.R"
)
run_script(
  "01_Data_processing", "01_mammals_distributions",
  "03_refine_distribution_ranges.R"
)
run_script("01_Data_processing", "01_mammals_distributions", "04_overlap_HKH.R")
run_script("01_Data_processing", "01_mammals_distributions", "05_overlap_PA.R")
run_script(
  "01_Data_processing", "01_mammals_distributions",
  "06_identify_border_species.R"
)
run_script("01_Data_processing", "01_mammals_distributions", "08_join_datasets.R")
run_script(
  "01_Data_processing", "01_mammals_distributions",
  "09_align_speciesrange_to_hkh.R"
)

# Red Lists: taxonomic matching and IUCN global and national assessments
#   (need IUCN_REDLIST_KEY in .Renviron). Their outputs are not read by
#   any script yet: the Red List columns of the species table were added
#   by hand
run_script("01_Data_processing", "02_red_lists", "00_taxonomic_standardization.R")
run_script("01_Data_processing", "02_red_lists", "IUCN_global.R")
run_script("01_Data_processing", "02_red_lists", "IUCN_national.R")
