
source(here::here("R/00_Config_file.R"))

#---------------------------------------------#
# load files
#---------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_ANALYSES.xlsx")
)

#---------------------------------------------#
# how many species are shared across at least one border; more borders
#---------------------------------------------#

country_pair_counts <- species_list |>
  select(species, country_pairs) |>
  tidyr::separate_rows(country_pairs, sep = ";") |>
  mutate(country_pairs = stringr::str_trim(country_pairs)) |>
  group_by(species) |>
  summarise(
    n_country_pairs = n_distinct(
      country_pairs[
        !is.na(country_pairs) &
          !country_pairs %in% c("", "NA")
      ]
    ),
    .groups = "drop"
  )

country_pair_counts


country_pair_counts |>
  summarise(
    n_total_species = n(),
    
    n_at_least_one = sum(n_country_pairs >= 1),
    pct_at_least_one = 100 * n_at_least_one / n_total_species,
    
    n_more_than_one = sum(n_country_pairs > 1),
    pct_more_than_one = 100 * n_more_than_one / n_at_least_one
  )

#----------------------------------------------------------#
# how much of their range located within boarders and which are species whith a lot of range within border regions
#----------------------------------------------------------#

#  range percentage per species
species_border_range <- species_list |>
  select(species, pct_HKH_range_in_borders) |>
  distinct()


# Species with >10% of their HKH range in border regions
border_range_summary <- species_border_range |>
  summarise(
    n_species_with_data = n(),
    n_over_10pct = sum(pct_HKH_range_in_borders > 10),
    n_over_10pct =
      100 * n_over_10pct / n_species_with_data
  )

border_range_summary

#----------------------------------------------------------#
# #  transboundary species of conservation concern
#----------------------------------------------------------#

# global and national 

species_concern <- species_list |>
  group_by(species) |>
  summarise(
    global_concern = any(
      status_summary_global == "threatened",
      na.rm = TRUE
    ),
    national_concern = any(
      status_summary_national == "threatened",
      na.rm = TRUE
    ),
    .groups = "drop"
  )

transboundary_concern_summary <- species_concern |>
  semi_join(
    country_pair_counts |>
      filter(n_country_pairs >= 1),
    by = "species"
  ) |>
  summarise(
    n_transboundary = n(),
    
    n_global_concern = sum(global_concern),
    pct_global_concern =
      100 * n_global_concern / n_transboundary,
    
    n_national_concern = sum(national_concern),
    pct_national_concern =
      100 * n_national_concern / n_transboundary
  )

transboundary_concern_summary


#----------------------------------------------------------#
# #  transboundary species assessed by national assessments
#----------------------------------------------------------#

#  
# check out columns contents
transb_assessed <- species_list|>
  select(species,year_assessed_national,status_summary_national,status_code_national,country_nat_ass,country_pairs)


# Unique species–country pairs

species_pairs <- species_list |>
  select(species, country_pairs) |>
  separate_rows(country_pairs, sep = ";") |>
  mutate(country_pairs = str_trim(country_pairs)) |>
  filter(
    !is.na(country_pairs),
    !country_pairs %in% c("", "NA")
  ) |>
  distinct(species, country_pairs) |>
  separate(
    country_pairs,
    into = c("country_1", "country_2"),
    sep = "-",
    remove = FALSE
  ) |>
  mutate(
    across(c(country_1, country_2), str_trim)
  )

# National assessments per species and country

# DD counts as an assessment.
# Missing values and NE do not count as an assessment.

# 🔁🔁 there are 6 species with conflicting national assessments resolve this 

national_assessments <- species_list |>
  transmute(
    species,
    country = str_trim(country_nat_ass),
    category = str_to_upper(str_trim(status_code_national)),
    year = as.numeric(year_assessed_national)
  ) |>
  filter(
    !is.na(country),
    !country %in% c("", "NA"),
    !is.na(category),
    !category %in% c("", "NA", "NE", "NOT ASSESSED")
  ) |>
  distinct() |>
  group_by(species, country) |>
  filter(
    if (all(is.na(year))) {
      TRUE
    } else {
      !is.na(year) & year == max(year, na.rm = TRUE)
    }
  ) |>
  # FALSE comes before TRUE: non-DD categories first
  arrange(category == "DD", .by_group = TRUE) |>
  slice_head(n = 1) |>
  ungroup() |>
  select(species, country, category)


assessment_conflicts <- national_assessments |>
  count(species, country) |>
  filter(n > 1)

assessment_conflicts


# assessment from each side of the border
pair_assessments <- species_pairs |>
  left_join(
    national_assessments |>
      rename(
        country_1 = country,
        category_1 = category
      ),
    by = c("species", "country_1")
  ) |>
  left_join(
    national_assessments |>
      rename(
        country_2 = country,
        category_2 = category
      ),
    by = c("species", "country_2")
  ) |>
  mutate(
    n_countries_assessed =
      as.integer(!is.na(category_1)) +
      as.integer(!is.na(category_2)),
    
    assessment_comparison = case_when(
      n_countries_assessed == 0 ~ "Neither assessed",
      n_countries_assessed == 1 ~ "One assessed",
      category_1 == category_2 ~ "Both assessed: same category",
      TRUE ~ "Both assessed: different categories"
    )
  )|>
  distinct()

#  individual comparisons
pair_assessments


# summarise assessmetns 
assessment_summary <- pair_assessments |>
  summarise(
    n_total_pairs = n(),
    
    n_both_assessed = sum(n_countries_assessed == 2),
    pct_both_assessed = 100 * n_both_assessed / n_total_pairs,
    
    n_different = sum(
      assessment_comparison == "Both assessed: different categories"
    ),
    pct_different = 100 * n_different / n_total_pairs,
    
    n_same = sum(
      assessment_comparison == "Both assessed: same category"
    ),
    pct_same = 100 * n_same / n_total_pairs,
    
    n_one_assessed = sum(n_countries_assessed == 1),
    pct_one_assessed = 100 * n_one_assessed / n_total_pairs,
    
    n_neither_assessed = sum(n_countries_assessed == 0),
    pct_neither_assessed = 100 * n_neither_assessed / n_total_pairs
  )

assessment_summary
