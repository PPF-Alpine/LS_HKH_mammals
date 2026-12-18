library(dplyr)
library(readxl)
library(rredlist)

#----------------------------------------------------------#
#        get species list 
#----------------------------------------------------------#

# The IUCN Red List API key is read from the environment variable
#   IUCN_REDLIST_KEY, set in a git-ignored .Renviron file
#   (usethis::edit_r_environ("project")); never write it in a script
iucn_key <- Sys.getenv("IUCN_REDLIST_KEY")

if (!nzchar(iucn_key)) {
  stop("Set IUCN_REDLIST_KEY in .Renviron (see the comment above).")
}

#----------------------------------------------------------#
# Load species list
#----------------------------------------------------------#

species_list <- read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx"
  )
)

df_missing_iucn <- species_list |>
  mutate(
    status_code_global = str_trim(
      as.character(status_code_global)
    )
  ) |>
  filter(
    is.na(status_code_global) |
      str_to_upper(status_code_global) %in%
      c("", "NA", "N/A", "NULL")
  )

# get dataframe with genus and species
spp <- df_missing_iucn |>
  transmute(
    original_name = species |>
      str_replace_all("_", " ") |>
      str_squish(),
    genus = word(original_name, 1),
    specific_epithet = word(original_name, 2)
  ) |>
  filter(
    !is.na(genus),
    !is.na(specific_epithet)
  ) |>
  distinct()

#----------------------------------------------------------#
#   get a dataframe with info of interest for all species 
#----------------------------------------------------------#
get_first_field <- function(x, fields) {
  
  for (field in fields) {
    value <- x[[field]]
    
    if (
      !is.null(value) &&
      length(value) > 0 &&
      !is.na(value[[1]]) &&
      value[[1]] != ""
    ) {
      return(as.character(value[[1]]))
    }
  }
  
  NA_character_
}


#----------------------------------------------------------#
# GBIF name resolution
#----------------------------------------------------------#

get_gbif_candidates <- function(
    original_name,
    genus,
    specific_epithet
) {
  
  gbif_match <- tryCatch(
    rgbif::name_backbone(
      name = original_name,
      kingdom = "Animalia",
      class = "Mammalia"
    ),
    error = function(e) NULL
  )
  
  # Always retain the original name as the first candidate
  original_candidate <- tibble(
    original_name = original_name,
    candidate_name = original_name,
    candidate_source = "Original name",
    candidate_priority = 1L,
    gbif_status = NA_character_,
    gbif_match_type = NA_character_,
    gbif_confidence = NA_real_
  )
  
  if (is.null(gbif_match)) {
    return(original_candidate)
  }
  
  accepted_name <- get_first_field(
    gbif_match,
    c(
      "acceptedCanonicalName",
      "acceptedScientificName",
      "canonicalName",
      "scientificName"
    )
  )
  
  accepted_key <- get_first_field(
    gbif_match,
    c("acceptedUsageKey", "usageKey")
  )
  
  gbif_status <- get_first_field(
    gbif_match,
    "status"
  )
  
  gbif_match_type <- get_first_field(
    gbif_match,
    "matchType"
  )
  
  gbif_confidence <- suppressWarnings(
    as.numeric(
      get_first_field(gbif_match, "confidence")
    )
  )
  
  # Obtain synonyms connected to the accepted GBIF taxon
  synonym_data <- if (!is.na(accepted_key)) {
    tryCatch(
      rgbif::name_usage(
        key = as.numeric(accepted_key),
        data = "synonyms"
      )$data,
      error = function(e) NULL
    )
  } else {
    NULL
  }
  
  synonym_names <- character()
  
  if (
    !is.null(synonym_data) &&
    nrow(synonym_data) > 0
  ) {
    
    if ("canonicalName" %in% names(synonym_data)) {
      synonym_names <- synonym_data$canonicalName
    } else if ("scientificName" %in% names(synonym_data)) {
      synonym_names <- synonym_data$scientificName
    }
  }
  
  alternative_candidates <- bind_rows(
    tibble(
      candidate_name = accepted_name,
      candidate_source = "GBIF accepted name",
      candidate_priority = 2L
    ),
    tibble(
      candidate_name = synonym_names,
      candidate_source = "GBIF synonym",
      candidate_priority = 3L
    )
  ) |>
    filter(
      !is.na(candidate_name),
      candidate_name != ""
    ) |>
    mutate(
      # Retain canonical binomials and remove authorship text
      candidate_name = paste(
        word(candidate_name, 1),
        word(candidate_name, 2)
      )
    ) |>
    filter(
      !is.na(word(candidate_name, 2))
    ) |>
    distinct(candidate_name, .keep_all = TRUE) |>
    mutate(
      original_name = original_name,
      gbif_status = gbif_status,
      gbif_match_type = gbif_match_type,
      gbif_confidence = gbif_confidence,
      .before = 1
    )
  
  bind_rows(
    original_candidate,
    alternative_candidates
  ) |>
    distinct(
      original_name,
      candidate_name,
      .keep_all = TRUE
    )
}

#----------------------------------------------------------#
# GBIF name resolution
#----------------------------------------------------------#

gbif_candidates <- pmap_dfr(
  spp,
  get_gbif_candidates
)

gbif_candidates |>
  count(original_name, name = "n_candidate_names") |>
  arrange(desc(n_candidate_names))


#----------------------------------------------------------#
# Query IUCN candidate names
#----------------------------------------------------------#

query_iucn_candidate <- function(
    original_name,
    candidate_name,
    candidate_source,
    candidate_priority,
    gbif_status,
    gbif_match_type,
    gbif_confidence
) {
  
  query_genus <- word(candidate_name, 1)
  query_species <- word(candidate_name, 2)
  
  result <- tryCatch(
    get_and_clean_iucn_full(
      genus = query_genus,
      species = query_species
    ),
    error = function(e) {
      return(NULL)
    }
  )
  
  if (is.null(result) || nrow(result) == 0) {
    return(
      tibble(
        original_name = original_name,
        iucn_queried_name = candidate_name,
        candidate_source = candidate_source,
        candidate_priority = candidate_priority,
        gbif_status = gbif_status,
        gbif_match_type = gbif_match_type,
        gbif_confidence = gbif_confidence,
        iucn_found = FALSE
      )
    )
  }
  
  result |>
    mutate(
      original_name = original_name,
      iucn_queried_name = candidate_name,
      candidate_source = candidate_source,
      candidate_priority = candidate_priority,
      gbif_status = gbif_status,
      gbif_match_type = gbif_match_type,
      gbif_confidence = gbif_confidence,
      iucn_found = TRUE,
      .before = 1
    )
}

#----------------------------------------------------------#
# Query IUCN candidate names
#----------------------------------------------------------#

iucn_candidate_results <- pmap_dfr(
  gbif_candidates,
  query_iucn_candidate
)




successful_iucn_matches <- iucn_candidate_results |>
  filter(!is.na(year_published)) |>
  select(
    original_name,
    iucn_queried_name,
    candidate_source,
    candidate_priority,
    gbif_status,
    gbif_match_type,
    gbif_confidence,
    sciname,
    year_published,
    everything()
  ) |>
  distinct()

successful_iucn_matches


unresolved_species <- iucn_candidate_results |>
  group_by(original_name) |>
  filter(
    all(
      is.na(year_published) |
        str_trim(as.character(year_published)) == ""
    )
  ) |>
  ungroup()


## 
taxonomy_lookup <- species_list |>
  transmute(
    original_name = species |>
      str_replace_all("_", " ") |>
      str_squish(),
    order,
    family
  ) |>
  distinct()



unresolved_species_summary <- iucn_candidate_results |>
  group_by(original_name) |>
  summarise(
    names_checked = paste(
      unique(iucn_queried_name),
      collapse = "; "
    ),
    n_names_checked = n_distinct(iucn_queried_name),
    .groups = "drop"
  ) |>
  anti_join(
    iucn_candidate_results |>
      filter(
        !is.na(year_published),
        str_trim(as.character(year_published)) != ""
      ) |>
      distinct(original_name),
    by = "original_name"
  ) |>
  left_join(
    taxonomy_lookup,
    by = "original_name"
  ) |>
  relocate(
    order,
    family,
    .after = original_name
  )

unresolved_species_summary


writexl::write_xlsx(
  unresolved_species_summary,
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/unresolved_species_summary.xlsx"
  )
)
