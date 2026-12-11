#----------------------------------------------------------#
#   clean the rows where are > 1 national ass for same country (case for some subspecies)
#----------------------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx")
)|>
  rename(
    species = sciname,
    country_nat_ass = countries_iso,
    status_code_national = status_code,
    year_assessed_national =species_list_year
  )


repeated_assessments <- species_list_clean |>
  transmute(
    species,
    match_name = name_key(species),
    country = name_key(country_nat_ass),
    status_code = clean_status(status_code_national),
    year = year_assessed_national,
    reference = na_if(str_squish(publication_citation_national), "")
  ) |>
  left_join(name_lookup, by = "match_name", relationship = "many-to-one") |>
  mutate(species_id = coalesce(species_id, match_name)) |>
  filter(!is.na(species_id), !is.na(country), !is.na(status_code)) |>
  distinct(
    species_id, country, year, status_code, reference,
    .keep_all = TRUE
  ) |>
  group_by(species_id, country) |>
  filter(n() > 1) |>
  mutate(conflicting_codes = n_distinct(status_code) > 1) |>
  ungroup() |>
  select(
    species_id, species, country, year, status_code, reference,
    conflicting_codes
  ) |>
  arrange(species_id, country, year, status_code)

conflicting_assessments <- repeated_assessments |>
  filter(conflicting_codes)

View(conflicting_assessments)


species_list_clean <- species_list |>
  mutate(
    original_row = row_number(),
    country_key = name_key(country_nat_ass),
    assessment_year = as.integer(
      str_extract(as.character(year_assessed_national), "\\b[0-9]{4}\\b")
    )
  ) |>
  arrange(desc(assessment_year), original_row) |>
  group_by(species_id, country_key) |>
  filter(
    coalesce(country_key != "nepal", TRUE) |
      is.na(species_id) |
      row_number() == 1L
  ) |>
  ungroup() |>
  arrange(original_row) |>
  select(-original_row, -country_key, -assessment_year)

# PAKISTAN: Capra aegagrus blythi NT; Capra aegagrus chialtanensis LC
# PAKISTAN: Capra falconeri falconeri EN; capra falconeri megaceros VU
# PAKISTAN: Ovis vignei cycloceros VU; Ovis vignei punjabensis EN
# PAKISTAN: Ursus thibetanus thibetanus VU; Ursus thibetanus gedrosianus CR 
# PAKISTAN: Vulpes Vulpes NT; Vulpes vulpes montana DD

# INDIA: Trachypithecus pileatus durga EN; Trachypithecus pileatus tenebricus CR


assessment_fixes <- tibble::tribble(
  ~species_key, ~country_key, ~keep_code, ~assessment_note,
  "Capra aegagrus", "Pakistan", "NT",
  "Capra aegagrus blythi (NT); Capra aegagrus chialtanensis (LC)",
  "Capra falconeri", "Pakistan", "EN",
  "Capra falconeri falconeri (EN); Capra falconeri megaceros (VU)",
  "Ovis vignei", "Pakistan", "VU",
  "Ovis vignei cycloceros (VU); Ovis vignei punjabensis (EN)",
  "Ursus thibetanus", "Pakistan", "EN",
  "Ursus thibetanus thibetanus (EN); Ursus thibetanus gedrosianus (CR)",
  "Vulpes vulpes", "Pakistan", "NT",
  "Vulpes vulpes (NT); Vulpes vulpes montana (DD)",
  "Trachypithecus pileatus", "India", "EN",
  "Trachypithecus pileatus durga (EN); Trachypithecus pileatus tenebricus (CR)"
)

assessment_fixes <- assessment_fixes |>
  mutate(
    species_key = name_key(species_key),
    country_key = name_key(country_key)
  )

species_list_keyed <- species_list |>
  mutate(
    species_key = name_key(sciname),
    country_key = name_key(countries_iso),
    code_key = clean_status(status_code)
  )

# Check that each requested species, country and status exists before removing rows
unmatched_fixes <- assessment_fixes |>
  anti_join(
    species_list_keyed,
    by = c("species_key", "country_key", "keep_code" = "code_key")
  )

if (nrow(unmatched_fixes) > 0) {
  print(unmatched_fixes)
  stop("Check the species names, countries and status codes shown above.")
}

species_list_clean <- species_list_keyed |>
  left_join(
    assessment_fixes,
    by = c("species_key", "country_key"),
    relationship = "many-to-one"
  ) |>
  filter(is.na(keep_code) | code_key == keep_code) |>
  group_by(species_key, country_key) |>
  filter(is.na(keep_code) | row_number() == 1L) |>
  ungroup() |>
  mutate(notes = assessment_note) |>
  select(-species_key, -country_key, -code_key, -keep_code, -assessment_note)



#----------------------------------------------------------#
#   save
#----------------------------------------------------------#

writexl::write_xlsx(species_list_clean,
                    file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx"))



