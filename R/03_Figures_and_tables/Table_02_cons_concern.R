library(dplyr)
library(stringr)

# Table 2. Global and national conservation status of HKH mammals

source(here::here("R/00_Config_file.R"))


species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list",
    "species_list_HKH_mammals_ANALYSES.xlsx"
  ),na=c("NA")) |> select(
    species,
    country_nat_ass,
    status_code_national,
    status_summary_national,
    year_assessed_national,
    status_code_global,
    status_summary_global,
    year_assessed_global
  ) 
  
# Total number of unique HKH mammals
all_species <- species_list |>
  distinct(species)

n_total <- nrow(all_species)


# Global cons status
global_status_summary <- species_list |>
  transmute(
    species,
    status = coalesce(status_summary_global, "not assessed")
  ) |>
  distinct(species, status) |>
  count(status, name = "Number")

# National cons status: count each species once per status across countries
national_status_records <- species_list |>
  filter(
    !is.na(status_summary_national),
    status_summary_national != "not assessed"
  ) |>
  distinct(species, status = status_summary_national)

national_status_summary <- national_status_records |>
  count(status, name = "Number") |>
  bind_rows(
    tibble(
      status = "not assessed",
      Number = nrow(
        anti_join(all_species, national_status_records, by = "species")
      )
    )
  )

#  table labels
status_order <- c(
  "threatened", "not threatened", "data deficient", "not assessed"
)

global_rows <- tibble(
  status = status_order,
  `Assessment status` = c(
    "Global conservation concern",
    "Globally Least Concern",
    "Globally Data Deficient",
    "No global assessment"
  )
) |>
  left_join(global_status_summary, by = "status")

national_rows <- tibble(
  status = status_order,
  `Assessment status` = c(
    "National conservation concern (in at least one HKH country)",
    "Nationally Least Concern",
    "Nationally Data Deficient",
    "No country assessed the species nationally"
  )
) |>
  left_join(national_status_summary, by = "status")


# table 02
summary_table <- bind_rows(
  tibble(
    `Assessment status` = "**A. Global IUCN Red List assessments for HKH mammals**"
  ),
  global_rows,
  tibble(
    `Assessment status` = "**B. National Red List assessments for HKH mammals**"
  ),
  national_rows
) |>
  mutate(
    Number = coalesce(Number, 0L),
    Percentage = if_else(
      is.na(status),
      "",
      sprintf("%.0f%%", 100 * Number / n_total)
    ),
    Number = if_else(is.na(status), "", as.character(Number))
  ) |>
  select(`Assessment status`, Number, Percentage)

knitr::kable(
  summary_table,
  format = "pipe",
  align = c("l", "r", "r")
)
