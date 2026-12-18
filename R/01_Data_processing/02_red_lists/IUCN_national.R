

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
library(dplyr)
library(stringr)


#----------------------------------------------------------#
# Load data-----
#----------------------------------------------------------#

# load RL and HKH list
df <- readxl::read_xlsx(file.path(data_storage_path, "Datasets/species_list/species_metadata/species_list_HKH_mammals_TAXONOMIES.xlsx"))|>
  select(orig_checklist_name,accepted_name)|>
  rename(sciname=orig_checklist_name)


# national assessments in machine readable format 
folder <- file.path(
  data_storage_path,
  "Datasets/national_RL/mr_readable_versions")

files <- list.files(
  folder,
  pattern = "\\.(xlsx|csv)$",
  full.names = TRUE,
  ignore.case = TRUE)


nl <- lapply(files, function(f) {
  if (tolower(tools::file_ext(f)) == "csv") {
    readr::read_csv(f, show_col_types = FALSE)
  } else {
    readxl::read_excel(f)
  }
})

names(nl) <- tools::file_path_sans_ext(basename(files))


#----------------------------------------------------------#
# country wise sources --
#----------------------------------------------------------#

india_wl_s <- nl$India_wildlife_schedules_cleaned

india_forestry <- nl$forestry_mammals_india

pakistan_national_rl <- nl$pakistan_national_rl

#----------------------------------------------------------#
# national red list database --
#----------------------------------------------------------#

rl_db <- nl$national_assessment_webscraping_output
unique(rl_db$`Countries (ISO)`)

# extract relevant countries from national red list database

# Myanmar, Bangladesh, Nepal, India, Pakistan, Bhutan, Afghanistan, China
rl_db <- rl_db |>
  filter(`Countries (ISO)` %in% c(
    "Myanmar", "Bangladesh", "Nepal", "India",
    "Pakistan", "Bhutan", "Afghanistan", "China"
  ))

overview_sources <- 
  rl_db |>
  group_by(`Countries (ISO)`) |>
  distinct(`Year Assessed`,Publication,`Publication citation`)

#----------------------------------------------------------#
# clean national RED LIST DATABASE  --
#----------------------------------------------------------#

# clean rl database 
clean_rl_db <- rl_db  |>
  janitor::clean_names() |>
  mutate(
    genus = word(species_or_taxon, 1),
    species = word(species_or_taxon, 2),
    sciname = paste(genus, species),
    status_code = str_extract(status, "[A-Z]{2}(?=[^A-Za-z]*$)"))|> # clean characters
  select(sciname,
         genus,species,
         species_or_taxon,
         common_names,
         year_assessed,
         countries_iso,
         locality,
         publication,
         criteria_system,
         status,status_code,publication_citation)|>
  mutate(
    status_summary = case_when( # add a summary column for IUCN status
      status_code %in% c("CR", "EN", "VU", "NT","RE") ~ "threatened",
      status_code == "NE" ~ "not evaluated",
      status_code == "LC" ~ "not threatened",
      status_code == "DD" ~ "data deficient",
      TRUE ~ "NA"  
    )
  )|>
  rename(publication_national = publication)|>
  rename(publication_citation_national= publication_citation)|>
  rename(year_assessed_national = year_assessed)


#----------------------------------------------------------#
# clean data INDIA Government --
#----------------------------------------------------------#

#Ex=Extinct, E=Endangered, V=Vulnerable, I=Indeterminate, K=Insufficiently known & T=Threatened

# column category
# Ex = RE
# E = EN
# I = DD
# K = DD
# V = VU
# T = CR

india_rl <- india_forestry|>
  mutate(countries_iso = "India")|>
  mutate(year_assessed_national = "2017")|>
  mutate(publication_national = "A checklist of mammals of India, Ministry of forest and environment")|>
  mutate(publication_citation_national = "A checklist of mammals of India, M. Kamalakannan and C. Venkatraman, Zoological Survey of India, 2017")|>
  mutate(status_code_national = recode(category,
                                       "Ex" = "RE",
                                       "E"  = "EN",
                                       "I"  = "DD",
                                       "K"  = "DD",
                                       "V"  = "VU",
                                       "T"  = "CR"))|>
  mutate(
    status_summary_national = case_when( # add a summary column for IUCN status
      status_code_national %in% c("CR", "EN", "VU", "NT","RE") ~ "threatened",
      status_code_national == "NE" ~ "not evaluated",
      status_code_national == "LC" ~ "not threatened",
      status_code_national == "DD" ~ "data deficient",
      TRUE ~ "NA"  
    )
  )|>
  select(sciname,
         status_code_national,
         status_summary_national,countries_iso,year_assessed_national,publication_national,publication_citation_national)

#----------------------------------------------------------#
# clean data PAKISTAN  --
#----------------------------------------------------------#

## for pakistan and india there are not the most up to data lists --> complement assessment with this data
pakistan_rl <- pakistan_national_rl|>
  mutate(countries_iso = "Pakistan")|>
  mutate(year_assessed_national = "2003")|>
  mutate(publication_national = "Status and Red List of Pakistan’s Mammals, Pakistan Mammal Conservation Assessment & Management Plan Workshop ")|>
  mutate(publication_citation_national = "Kashif M. Sheikh, Sanjay Molur et al., 2003, Status and Red List of Pakistan's Mammals")|>
  rename(status_code_national = status_code)|>
  mutate(
    status_summary_national = case_when( # add a summary column for IUCN status
      status_code_national %in% c("CR", "EN", "VU", "NT","RE") ~ "threatened",
      status_code_national == "NE" ~ "not evaluated",
      status_code_national == "LC" ~ "not threatened",
      status_code_national == "DD" ~ "data deficient",
      TRUE ~ "NA"  
    )
  )|>
  select(sciname,
         status_code_national,
         status_summary_national,countries_iso,year_assessed_national,publication_national,publication_citation_national)


#----------------------------------------------------------#
# join national red list data for species -
#----------------------------------------------------------#
# most recent available sources to use to use 

# rl_db for: afghanistan (CAMP workshop report Chiroptera), bangladesh (national red list of mammals), bhutan (2002, 2003, 2005 CAMP workshop reports)
# china (RL of chinas vertebrates)
# myanmar (camp report chiroptera 2002), nepal (national red list)
# pakistan (pakistan_national_rl and CAMP workshop reports)
# india india forestry (india_wl_s)

# if species is assessed under more than one assessment prefer the most recent one and add others to column "other_assesments" 

# check for sciname match and accepted name match


# Join national Red List assessments to the taxonomy

name_key <- function(x) {
  na_if(str_to_lower(str_squish(x)), "")
}

taxonomy <- df |>
  mutate(
    sciname_key = name_key(sciname),
    accepted_key = name_key(accepted_name),
    species_id = coalesce(accepted_key, sciname_key)
  ) |>
  filter(!is.na(species_id))

species <- taxonomy |>
  group_by(species_id) |>
  summarise(
    sciname = na_if(
      paste(sort(unique(sciname[!is.na(sciname_key)])), collapse = "; "),
      ""
    ),
    accepted_name = first(accepted_name[!is.na(accepted_key)]),
    .groups = "drop"
  )

# Match either name, excluding names shared by multiple species
name_lookup <- taxonomy |>
  select(species_id, sciname_key, accepted_key) |>
  tidyr::pivot_longer(
    cols = c(sciname_key, accepted_key),
    values_to = "match_name",
    values_drop_na = TRUE
  ) |>
  distinct(species_id, match_name) |>
  add_count(match_name) |>
  filter(n == 1) |>
  select(-n)

matched_assessments <- bind_rows(
  clean_rl_db |>
    transmute(
      sciname,
      countries_iso,
      year_assessed_national = as.character(year_assessed_national),
      status_code_national = as.character(status_code),
      status_summary_national = status_summary,
      publication_national,
      publication_citation_national
    ),
  india_rl,
  pakistan_rl
) |>
  mutate(
    match_name = name_key(sciname),
    countries_iso = str_squish(countries_iso),
    year_assessed_national = as.integer(year_assessed_national)
  ) |>
  inner_join(name_lookup, by = "match_name", relationship = "many-to-one") |>
  select(-sciname, -match_name) |>
  distinct()

# Keep the latest assessment per species and country
national_rl_species <- matched_assessments |>
  arrange(
    desc(year_assessed_national),
    publication_national,
    publication_citation_national,
    status_code_national
  ) |>
  mutate(
    assessment_label = paste(
      coalesce(as.character(year_assessed_national), "year unknown"),
      coalesce(status_code_national, "status unknown"),
      coalesce(
        na_if(str_squish(publication_citation_national), ""),
        na_if(str_squish(publication_national), ""),
        "source unknown"
      ),
      sep = " | "
    )
  ) |>
  group_by(species_id, countries_iso) |>
  mutate(
    other_assessments = na_if(
      paste(assessment_label[-1], collapse = "; "),
      ""
    )
  ) |>
  slice_head(n = 1) |>
  ungroup() |>
  left_join(species, by = "species_id", relationship = "many-to-one") |>
  select(sciname, accepted_name, countries_iso,
         everything(), -species_id, -assessment_label) |>
  arrange(sciname, countries_iso)

# species without a matched assessment in any country
missing_national_rl <- species |>
  anti_join(matched_assessments, by = "species_id") |>
  select(sciname, accepted_name) |>
  arrange(coalesce(accepted_name, sciname))

nrow(missing_national_rl)
if (interactive()) View(missing_national_rl)


#----------------------------------------------------------#
#   save
#----------------------------------------------------------#

writexl::write_xlsx(national_rl_species,
                    file.path(data_storage_path, "Datasets/species_list/species_metadata/national_assessment_HKH_mammals.xlsx"))


#-
