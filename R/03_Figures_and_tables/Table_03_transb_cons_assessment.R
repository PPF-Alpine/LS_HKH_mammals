# Load configuration file (packages, functions, data_storage_path)
source(here::here("R/00_Config_file.R"))


# Table 3: Conservation concern and national Red List assessment coverage for transboundary mammals in the Hindu Kush Himalaya region

species_list_ass <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_ANALYSES.xlsx"
  ),na=c("NA")) |> 
  select(species,status_summary_national,status_code_national,country_nat_ass,status_summary_global,transboundary,country_pairs)


# get row per species and border pair
species_list_transb <- species_list_ass |>
  filter(transboundary == TRUE, !is.na(country_pairs)) |>
  distinct(species, country_pairs) |>
  separate_longer_delim(country_pairs, delim = ";") |>
  mutate(country_pairs = str_trim(country_pairs)) |>
  filter(country_pairs != "") |>
  separate_wider_delim(
    country_pairs,
    delim = "-",
    names = c("country_a", "country_b")
  ) |>
  mutate(across(c(country_a, country_b), str_trim)) |>
  distinct(species, country_a, country_b)


assessment_lookup <- species_list_ass |>
  transmute(
    species,
    country = str_trim(country_nat_ass),
    status_summary_global,
    status_summary_national,
    status_national = str_trim(status_code_national)
  ) |>
  filter(!is.na(country), country != "", !is.na(status_national), status_national != "") |>
  distinct()



#  national assessment code for each species and country.
# NE means Not Evaluated and does not count as an assessment.
national_codes <- assessment_lookup |>
  transmute(
    species,
    country,
    status_national = str_to_upper(str_trim(status_national))) |>
  filter(
    !is.na(status_national),
    !status_national %in% c("", "NE", "NOT EVALUATED", "NOT ASSESSED")
  ) |>
  distinct()

#   national assessment on each side of the border
pair_assessments <- species_list_transb |>
  left_join(
    national_codes |> rename(status_a = status_national),
    by = c("species", "country_a" = "country"),
    relationship = "many-to-one"
  ) |>
  left_join(
    national_codes |> rename(status_b = status_national),
    by = c("species", "country_b" = "country"),
    relationship = "many-to-one") |>
  mutate(
    n_assessed = as.integer(!is.na(status_a)) +
      as.integer(!is.na(status_b)))

# A. Count unique transboundary species
transboundary_species <- species_list_transb |>
  distinct(species)

n_species <- nrow(transboundary_species)

species_counts <- species_list_ass |>
  semi_join(transboundary_species, by = "species") |>
  group_by(species) |>
  summarise(
    global_concern = any(
      str_to_lower(str_trim(status_summary_global)) == "threatened",
      na.rm = TRUE),
    national_concern = any(
      str_to_lower(str_trim(status_summary_national)) == "threatened",
      na.rm = TRUE),
    .groups = "drop"
  ) |>
  summarise(
    global_concern = sum(global_concern),
    national_concern = sum(national_concern))

# B. Count species–border pairs
n_pairs <- nrow(pair_assessments)

pair_counts <- pair_assessments |>
  summarise(
    both = sum(n_assessed == 2),
    different = sum(n_assessed == 2 & status_a != status_b, na.rm = TRUE),
    same = sum(n_assessed == 2 & status_a == status_b, na.rm = TRUE),
    one = sum(n_assessed == 1),
    neither = sum(n_assessed == 0)
  )

# table
section_a <- tibble(
  `Assessment status` = c(
    "Global conservation concern",
    "National conservation concern (in at least one assessment)"),
  Number = c(species_counts$global_concern, species_counts$national_concern),
  denominator = n_species)

section_b <- tibble(
  `Assessment status` = c(
    "Assessed in both countries in the pair",
    "↳ Different assessment categories",
    "↳ Same assessment category",
    "Assessed in only one country in the pair",
    "Assessed in neither country in the pair"),
  Number = c(
    pair_counts$both, pair_counts$different, pair_counts$same,
    pair_counts$one, pair_counts$neither),
  denominator = n_pairs)

summary_table <- bind_rows(
  tibble(
    `Assessment status` = "**A. Transboundary mammals of conservation concern**"
  ),
  section_a,
  tibble(
    `Assessment status` = "**B. Availability of national assessments for transboundary species**"
  ),
  section_b) |>
  mutate(
    Percentage = if_else(
      is.na(Number),
      "",
      sprintf("%.0f%%", 100 * Number / denominator)
    ),
    Number = coalesce(as.character(Number), "")
  ) |>
  select(`Assessment status`, Number, Percentage)

knitr::kable(summary_table, format = "pipe", align = c("l", "r", "r"))
