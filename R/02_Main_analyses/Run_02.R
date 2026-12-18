#----------------------------------------------------------#
#
#
#                 LS_HKH_mammals
#
#            Source all code for main analyses             
#
#
#                  Lotta Schultz
#            (run order: Ondrej Mottl)
#                      2026
#
#----------------------------------------------------------#

# Sources the main analyses of 02_Main_analyses in the order in which
# their inputs are made. Run R/01_Data_processing/Run_01.R first (or
# have its outputs in the data folder).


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

# Biodiversity dimensions and the composite index
#   (04_look_up_sp_in_raster.R is an interactive helper and is not run)
run_script("02_Main_analyses", "biodiversity_patterns", "01_total_species_richness.R")
run_script(
  "02_Main_analyses", "biodiversity_patterns",
  "02_weighted_range_restrictions.R"
)
run_script("02_Main_analyses", "biodiversity_patterns", "03_community_matrix.R")
run_script("02_Main_analyses", "biodiversity_patterns", "05_uniqueness.R")
# RL_assessments/01 and 02 write the same two rasters as these two scripts
#   (with other rules to match species to rasters); keep one pair
run_script(
  "02_Main_analyses", "biodiversity_patterns",
  "06_threathened_richness_global.R"
)
run_script(
  "02_Main_analyses", "biodiversity_patterns",
  "06_threathened_richness_national.R"
)
run_script(
  "02_Main_analyses", "biodiversity_patterns",
  "07_calculate_biodiversity_index.R"
)

# Overlap of biodiversity importance, climate velocity and human footprint
run_script(
  "02_Main_analyses", "priority_areas",
  "01_spatial_overlap_biodiv_temp_hfi.R"
)

# Protection of species
run_script("02_Main_analyses", "protected_areas", "02_species_level_protection.R")

# Red List comparisons
run_script("02_Main_analyses", "RL_assessments", "03_nat_global_assessment_comparison.R")

# Border regions: species of conservation concern, overlaps, protected-area
#   coverage and the model of protection
run_script(
  "02_Main_analyses", "inform_transb_conservation",
  "01_transboundary_mammals_cons_concern.R"
)
run_script(
  "02_Main_analyses", "inform_transb_conservation",
  "02_shared_biodiv_imp_hfi_temp.R"
)
run_script(
  "02_Main_analyses", "inform_transb_conservation",
  "03_TPCA_coverage_border_regions.R"
)
run_script(
  "02_Main_analyses", "inform_transb_conservation",
  "04_TPCA_coverage_species.R"
)
run_script(
  "02_Main_analyses", "inform_transb_conservation",
  "05_TPCA_prio_areas_GLM.R"
)

# Other climate scenarios and buffer distances (Supplement); the combine
#   scripts read the outputs of the others in the same folder
path_alternatives <-
  here::here(
    "R", "02_Main_analyses", "inform_transb_conservation",
    "alternative_clim_scenarios_and_buffer_distances"
  )

for (scenario in c("rcp8550", "rcp7030", "rcp2610")) {
  vec_scripts <-
    list.files(
      file.path(path_alternatives, scenario),
      pattern = "^shared_.*[.]R$"
    )

  vec_combine <-
    list.files(
      file.path(path_alternatives, scenario),
      pattern = "^combine_.*[.]R$"
    )

  for (script in c(vec_scripts, vec_combine)) {
    run_script(
      "02_Main_analyses", "inform_transb_conservation",
      "alternative_clim_scenarios_and_buffer_distances", scenario, script
    )
  }
}
