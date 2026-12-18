library(dplyr)
library(flextable)

# Load configuration file (packages, functions, data_storage_path)
source(here::here("R/00_Config_file.R"))


input_dir <- file.path(
  data_storage_path, "Output/priority_indices/dataframes"
)
manuscript_dir <- file.path(data_storage_path, "MS_FIG_TABL")
table_dir <- file.path(manuscript_dir, "Tables")

# RCP 8.5 -------------------------------------------------------------

tertiles_85 <- bind_rows(
  `10` = readxl::read_excel(file.path(input_dir, "border_tertile_pct_10km.xlsx")),
  `25` = readxl::read_excel(file.path(input_dir, "border_tertile_pct_25km.xlsx")),
  `50` = readxl::read_excel(file.path(input_dir, "border_tertile_pct_50km.xlsx")),
  .id = "buffer_km"
)

overlap_85 <- bind_rows(
  `10` = readxl::read_excel(file.path(input_dir, "biodiv_pressure_overlap_10km.xlsx")),
  `25` = readxl::read_excel(file.path(input_dir, "biodiv_pressure_overlap_25km.xlsx")),
  `50` = readxl::read_excel(file.path(input_dir, "biodiv_pressure_overlap_50km.xlsx")),
  .id = "buffer_km"
)

# RCP 7.0  

tertiles_37 <- bind_rows(
  `10` = readxl::read_excel(file.path(input_dir, "rcp_37_border_tertile_pct_10km.xlsx")),
  `25` = readxl::read_excel(file.path(input_dir, "rcp_37_border_tertile_pct_25km.xlsx")),
  `50` = readxl::read_excel(file.path(input_dir, "rcp_37_border_tertile_pct_50km.xlsx")),
  .id = "buffer_km"
)

overlap_37 <- bind_rows(
  `10` = readxl::read_excel(file.path(input_dir, "rcp_37_biodiv_pressure_overlap_10km.xlsx")),
  `25` = readxl::read_excel(file.path(input_dir, "rcp_37_biodiv_pressure_overlap_25km.xlsx")),
  `50` = readxl::read_excel(file.path(input_dir, "rcp_37_biodiv_pressure_overlap_50km.xlsx")),
  .id = "buffer_km"
)

# RCP 2.1 

tertiles_21 <- bind_rows(
  `10` = readxl::read_excel(file.path(input_dir, "rcp2620_border_tertile_pct_10km.xlsx")),
  `25` = readxl::read_excel(file.path(input_dir, "rcp2620_border_tertile_pct_25km.xlsx")),
  `50` = readxl::read_excel(file.path(input_dir, "rcp2620_border_tertile_pct_50km.xlsx")),
  .id = "buffer_km"
)

overlap_21 <- bind_rows(
  `10` = readxl::read_excel(file.path(input_dir, "rcp2620_biodiv_pressure_overlap_10km.xlsx")),
  `25` = readxl::read_excel(file.path(input_dir, "rcp2620_biodiv_pressure_overlap_25km.xlsx")),
  `50` = readxl::read_excel(file.path(input_dir, "rcp2620_biodiv_pressure_overlap_50km.xlsx")),
  .id = "buffer_km"
)

# 

scenario_order <- c("SSP5-8.5", "SSP3-7.0", "SSP1-2.6")

indicator_order <- c(
  "Biodiversity composite",
  "Human Footprint",
  paste0("Temperature velocity (", scenario_order, ")")
)

table_tertile_distr <- bind_rows(
  `SSP5-8.5` = tertiles_85,
  `SSP3-7.0` = tertiles_37 |> filter(variable == "Temperature velocity"),
  `SSP1-2.6` = tertiles_21 |> filter(variable == "Temperature velocity"),
  .id = "scenario"
) |>
  mutate(
    buffer_km = as.integer(buffer_km),
    indicator = case_when(
      variable == "Biodiversity importance" ~ "Biodiversity composite",
      variable %in% c("HFI", "Human Footprint Index") ~ "Human Footprint",
      variable == "Temperature velocity" ~
        paste0("Temperature velocity (", scenario, ")")
    )
  ) |>
  filter(!is.na(indicator)) |>
  arrange(match(indicator, indicator_order), buffer_km) |>
  mutate(across(c(pct_high, pct_medium, pct_low), ~ round(.x, 1))) |>
  select(
    Indicator = indicator,
    `Buffer distance (km)` = buffer_km,
    `% high` = pct_high,
    `% medium` = pct_medium,
    `% low` = pct_low,
    `Cells (n)` = n_valid_cells
  )

# Combine overlap results for all scenarios and distances --------------

table_overlap_biodiv <- bind_rows(
  `SSP5-8.5` = overlap_85,
  `SSP3-7.0` = overlap_37,
  `SSP1-2.6` = overlap_21,
  .id = "scenario"
) |>
  mutate(
    buffer_km = as.integer(buffer_km),
    across(starts_with("pct_"), ~ round(.x, 1))
  ) |>
  arrange(match(scenario, scenario_order), buffer_km)



#----------------------------------------------------------#
# save as xlsx
#----------------------------------------------------------#

writexl::write_xlsx(table_tertile_distr,file.path(data_storage_path, "MS_FIG_TABL/Tables/table_tertile_distr.xlsx"))


writexl::write_xlsx(table_overlap_biodiv,file.path(data_storage_path, "MS_FIG_TABL/Tables/table_overlap_biodiv.xlsx"))

