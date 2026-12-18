#----------------------------------------------------------#

# Load configuration file
source(here::here("R/00_Config_file.R"))

#----------------------------------------------------------#
# Load packages -----
#----------------------------------------------------------#

library(dplyr)
library(rmdd)

#----------------------------------------------------------#
# Load data-----
#----------------------------------------------------------#

# load RL and HKH list
df <- readxl::read_xlsx(file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_ANALYSES.xlsx"))

head(df)

# The IUCN Red List API key is read from the environment variable
#   IUCN_REDLIST_KEY, set in a git-ignored .Renviron file
#   (usethis::edit_r_environ("project")); never write it in a script
iucn_key <- Sys.getenv("IUCN_REDLIST_KEY")

if (!nzchar(iucn_key)) {
  stop("Set IUCN_REDLIST_KEY in .Renviron (see the comment above).")
}


mdd_names <- df |>
  transmute(mdd_name = str_squish(species)) |>
  filter(!is.na(mdd_name), mdd_name != "") |>
  distinct()

# use rmdd to get synonyms 
checklist <- mdd_checklist_records()
synonyms  <- mdd_synonym_records()

bb <- build_mdd_match_backbone(
  checklist = checklist,
  synonyms = synonyms)

matches <- mdd_matching(
  mdd_names$mdd_name,
  target_df = bb,
  max_dist = 0)

matches_select <- matches|>
  select(input_name,orig_name,orig_genus,
         orig_species,matched_name_id,matched_name,matched_author,taxon_status,
         accepted_id,accepted_name,accepted_genus,accepted_species,accepted_author)|>
  rename(orig_checklist_name=input_name) |>
  mutate(accepted_id = as.character(accepted_id)) |>
  left_join(
    checklist |>
      transmute(
        accepted_id = as.character(id),
        mdd_family = family,
        mdd_order = order
      ),
    by = "accepted_id",
    relationship = "many-to-one",
    na_matches = "never"
  )|>
  relocate(mdd_family,.before=orig_checklist_name)|>
  relocate(mdd_order,.before = mdd_family)

#---------------------------------------------#
# save 
#---------------------------------------------#

writexl::write_xlsx(
  matches_select,
  file.path(data_storage_path, "Datasets/species_list/species_metadata/species_list_HKH_mammals_TAXONOMIES.xlsx"))


