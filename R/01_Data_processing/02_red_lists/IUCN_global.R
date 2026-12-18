
#----------------------------------------------------------#

# Load configuration file
source(here::here("R/00_Config_file.R"))

#----------------------------------------------------------#
# Load packages -----
#----------------------------------------------------------#

library(here)
library(rredlist)
library(rlist)
library(purrr)


# The IUCN Red List API key is read from the environment variable
#   IUCN_REDLIST_KEY, set in a git-ignored .Renviron file
#   (usethis::edit_r_environ("project")); never write it in a script
iucn_key <- Sys.getenv("IUCN_REDLIST_KEY")

if (!nzchar(iucn_key)) {
  stop("Set IUCN_REDLIST_KEY in .Renviron (see the comment above).")
}

#----------------------------------------------------------#
# Load data-----
#----------------------------------------------------------#

# load RL and HKH list
df <- readxl::read_xlsx(file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_TAXONOMIES.xlsx"))|>
  select(orig_checklist_name,accepted_name)


#----------------------------------------------------------#
#        get the species names in format
#----------------------------------------------------------#

# get dataframe with genus and species
spp <- df |>
  select(species) |>
  # Separate into genus and species by space
  separate(species, into = c("genus", "species"), sep = " ", remove = FALSE)|>
  distinct()


#sp_assessment_list <- rl_species_latest(genus = "Ovis", species = "ammon",key=iucn_key)

#----------------------------------------------------------#
#   get a dataframe with info of interest for all species 
#----------------------------------------------------------#

spp <- spp|>
  select(genus,species)

# Apply across all species
assessment_threats_complete <- pmap_dfr(spp[, c("genus", "species")], get_and_clean_iucn_full)

### use this one to check for synyms
spp <- df |>
  dplyr::transmute(
    orig_checklist_name = stringr::str_squish(orig_checklist_name),
    accepted_name = stringr::str_squish(accepted_name)
  ) |>
  dplyr::filter(!is.na(orig_checklist_name), orig_checklist_name != "") |>
  dplyr::distinct()

assessment_threats_complete <- purrr::pmap_dfr(
  spp,
  get_and_clean_iucn_full
)

assessment_threats_complete |>
  dplyr::count(iucn_matched_on)

#----------------------------------------------------------#
#  clean and check duplicates 
#----------------------------------------------------------#

assessment_threats_complete|>
 distinct(sciname)|>
  count()

#----------------------------------------------------------#
#   save
#----------------------------------------------------------#

writexl::write_xlsx(assessment_threats_complete,
  file.path(data_storage_path, "Datasets/species_list/species_metadata/global_assessment_HKH_mammals.xlsx"))
