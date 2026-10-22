

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx")
)

names(species_list)

# national assessments
folder <- file.path(
  data_storage_path,
  "Datasets/national_RL/mr_readable_versions"
)

files <- list.files(
  folder,
  pattern = "\\.(xlsx|csv)$",
  full.names = TRUE,
  ignore.case = TRUE
)

nl <- lapply(files, function(f) {
  if (tolower(tools::file_ext(f)) == "csv") {
    readr::read_csv(f, show_col_types = FALSE)
  } else {
    readxl::read_excel(f)
  }
})

names(nl) <- tools::file_path_sans_ext(basename(files))

# Check filenames and columns
names(nl)
lapply(nl, names)

# View the first dataset
View(nl[[1]])


df_missing_national <- species_list |>
  mutate(
    status_code_national = str_trim(
      as.character(status_code_national)
    )
  ) |>
  filter(
    is.na(status_code_national) |
      str_to_upper(status_code_national) %in%
      c("", "NA", "N/A", "NULL")
  )


############ find missing national assessment codes

library(dplyr)
library(stringr)

# Standardise names for matching
clean_name <- function(x) {
  str_to_lower(str_squish(x))
}

national_assessments <- bind_rows(
  nl$forestry_mammals_india |>
    transmute(
      sciname,
      status_found = as.character(category),
      country_found = "IND",
      source = "forestry_mammals_india"
    ),
  
  nl$national_assessment_webscraping_output |>
    transmute(
      sciname = `Species or Taxon`,
      status_found = as.character(Status),
      country_found = `Countries (ISO)`,
      source = Publication
    ),
  
  nl$pakistan_national_rl |>
    transmute(
      sciname,
      status_found = as.character(status_code),
      country_found = "PAK",
      source = "pakistan_national_rl"
    )
) |>
  mutate(name_match = clean_name(sciname)) |>
  filter(!is.na(name_match), name_match != "") |>
  distinct()

# Cross-check species with missing national status
check_national <- df_missing_national |>
  select(species_id, species, status_code_national) |>
  mutate(name_match = clean_name(species)) |>
  left_join(
    national_assessments,
    by = "name_match",
    relationship = "many-to-many"
  ) |>
  select(-name_match)

View(check_national)

# Show matches with an actual status
matches_found <- check_national |>
  filter(
    !is.na(status_found),
    !str_to_upper(str_trim(status_found)) %in%
      c("", "NA", "N/A", "NULL")
  )

View(matches_found)


df_mixed_national <- species_list |>
  mutate(
    status_code_national = str_trim(as.character(status_code_national)),
    missing_national = is.na(status_code_national) |
      str_to_upper(status_code_national) %in% c("", "NA", "N/A", "NULL")
  ) |>
  group_by(species) |>
  filter(any(missing_national) & any(!missing_national)) |>
  ungroup() |>
  select(-missing_national)
