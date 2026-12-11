

flatten_assessment_full <- function(assessment, genus, species) {
  if (is.null(assessment) || length(assessment) == 0) {
    return(tibble(
      sciname = paste(genus, species),
      year_published = NA,
      criteria = NA,
      citation = NA,
      red_list_version = NA,
      red_list_code = NA,
      threats_code = NA,
      threats_description = NA,
      stresses_code = NA,
      stresses_description = NA,
      common_name = NA,
      order_name = NA,
      family_name = NA,
      pop_trend_global = NA,
      range = NA,
      habitats_iucn = NA,
      threats_summary = NA,
      country_code_global = NA,
      ecosystem_description_iucn = NA,
      ecosystem_code_iucn = NA,
      conservation_action_code_iucn = NA,
      conservation_action_description_iucn = NA
    ))
  }
  
  get_or_na <- function(x) {
    if (is.null(x)) return(NA)
    if (length(x) == 0) return(NA)
    return(x)
  }
  
  safe_extract <- function(x, ...) {
    tryCatch(purrr::pluck(x, ...), error = function(e) NA)
  }
  
  tibble(
    sciname = paste(genus, species),
    year_published = get_or_na(assessment$year_published),
    criteria = get_or_na(assessment$criteria),
    citation = get_or_na(assessment$citation),
    red_list_version = safe_extract(assessment, "red_list_category", "version"),
    red_list_code = safe_extract(assessment, "red_list_category", "code"),
    threats_code = paste(get_or_na(safe_extract(assessment, "threats", "code")), collapse = "; "),
    threats_description = paste(get_or_na(safe_extract(assessment, "threats", "description")), collapse = "; "),
    stresses_code = paste(get_or_na(safe_extract(assessment, "stresses", "code")), collapse = "; "),
    stresses_description = paste(get_or_na(safe_extract(assessment, "stresses", "description")), collapse = "; "),
    common_name = {
      cn <- safe_extract(assessment, "taxon", "common_names")
      if (is.data.frame(cn) && "name" %in% names(cn)) {
        paste(unique(na.omit(cn$name)), collapse = "; ")
      } else {
        NA
      }
    },
    order_name = safe_extract(assessment, "taxon", "order_name"),
    family_name = safe_extract(assessment, "taxon", "family_name"),
    pop_trend_global = safe_extract(assessment, "population_trend", "description", "en"),
    range = safe_extract(assessment, "documentation", "range"),
    habitats_iucn = paste(get_or_na(safe_extract(assessment, "documentation", "habitats")), collapse = "; "),
    threats_summary = paste(get_or_na(safe_extract(assessment, "documentation", "threats")), collapse = "; "),
    country_code_global = paste(get_or_na(safe_extract(assessment, "locations", "code")), collapse = "; "),
    
    # 🔽 New IUCN fields below
    ecosystem_description_iucn = paste(get_or_na(safe_extract(assessment, "habitats", "description")), collapse = "; "),
    ecosystem_code_iucn = paste(get_or_na(safe_extract(assessment, "habitats", "code")), collapse = "; "),
    conservation_action_code_iucn = paste(get_or_na(safe_extract(assessment, "conservation_actions", "code")), collapse = "; "),
    conservation_action_description_iucn = paste(get_or_na(safe_extract(assessment, "conservation_actions", "description")), collapse = "; ")
  )
}


get_and_clean_iucn_full <- function(genus, species) {
  Sys.sleep(1.5)  #
  tryCatch({
    res <- rl_species_latest(genus = genus, species = species, key = iucn_key)
    flatten_assessment_full(res, genus, species)
  }, error = function(e) {
    message(paste("No IUCN assessment available for", genus, species, ":", e$message))
    flatten_assessment_full(NULL, genus, species)
  })
}



######### use this one to check also for synonyms on iucn !

get_and_clean_iucn_full <- function(orig_checklist_name, accepted_name = NA_character_) {
  split_name <- function(name) {
    parts <- strsplit(name, " ", fixed = TRUE)[[1]]
    if (length(parts) != 2L || any(!nzchar(parts))) {
      stop("Expected a species binomial, got: ", name, call. = FALSE)
    }
    parts
  }
  
  find_global_assessment <- function(name) {
    parts <- split_name(name)
    Sys.sleep(1.5)
    
    # Read the JSON as a list so each assessment retains its own scopes.
    response <- tryCatch(
      rredlist::rl_species_(
        genus = parts[1],
        species = parts[2],
        key = iucn_key
      ),
      error = function(e) {
        if (grepl("\\b404\\b|\\bnot found\\b", conditionMessage(e),
                  ignore.case = TRUE)) {
          return(NULL)
        }
        stop(e)
      }
    )
    
    if (is.null(response)) return(NULL)
    
    assessments <- jsonlite::fromJSON(
      response, simplifyVector = FALSE
    )$assessments
    
    global <- purrr::keep(assessments, function(x) {
      any(purrr::map_lgl(x$scopes, function(scope) {
        identical(as.character(scope$code), "1")
      }))
    })
    
    if (length(global) == 0L) return(NULL)
    
    # Prefer IUCN's latest flag, then use publication year to break ties.
    latest <- purrr::map_lgl(global, function(x) isTRUE(x$latest))
    year <- purrr::map_int(global, function(x) {
      as.integer(purrr::pluck(x, "year_published", .default = NA_integer_))
    })
    global[[order(latest, year, decreasing = TRUE)[1]]]
  }
  
  orig_checklist_name <- stringr::str_squish(orig_checklist_name)
  accepted_name <- stringr::str_squish(accepted_name)
  original_parts <- split_name(orig_checklist_name)
  
  message("Processing ", orig_checklist_name)
  
  result <- find_global_assessment(orig_checklist_name)
  query_name <- orig_checklist_name
  matched_on <- "orig_checklist_name"
  
  if (is.null(result) && !is.na(accepted_name) &&
      nzchar(accepted_name) && accepted_name != orig_checklist_name) {
    result <- find_global_assessment(accepted_name)
    query_name <- accepted_name
    matched_on <- "accepted_name"
  }
  
  assessment <- NULL
  if (!is.null(result)) {
    Sys.sleep(1.5)
    assessment <- rredlist::rl_assessment(
      id = result$assessment_id,
      key = iucn_key
    )
  }
  
  flatten_assessment_full(assessment, original_parts[1], original_parts[2]) |>
    dplyr::mutate(
      accepted_name = .env$accepted_name,
      iucn_query_name = if (is.null(result)) NA_character_ else query_name,
      iucn_assessed_name = purrr::pluck(
        result, "taxon_scientific_name", .default = NA_character_
      ),
      iucn_matched_on = if (is.null(result)) "no_global_assessment" else matched_on,
      .after = sciname
    )
}
