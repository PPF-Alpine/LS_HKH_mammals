# Load configuration file (packages, functions, data_storage_path)
source(here::here("R/00_Config_file.R"))


#----------------------------------------------------------#
# RCP 8.5 
#----------------------------------------------------------#

# tertile distribution in border regions 
dist_25 <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/border_tertile_pct_25km.xlsx"))

dist_50 <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/border_tertile_pct_50km.xlsx"))


dist_10 <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/border_tertile_pct_10km.xlsx"))


# overlap with high biodiversity
dist_25_ov <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/biodiv_pressure_overlap_25km.xlsx"))

dist_50_ov <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/biodiv_pressure_overlap_50km.xlsx"))


dist_10_ov <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/biodiv_pressure_overlap_10km.xlsx"))


#----------------------------------------------------------#
# RCP 3.7
#----------------------------------------------------------#
# tertile distribution in border regions 
dist_25 <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp_37_border_tertile_pct_25km.xlsx"))

dist_50 <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp_37_border_tertile_pct_50km.xlsx"))


dist_10 <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp_37_border_tertile_pct_10km.xlsx"))


# overlap with high biodiversity
dist_25_ov <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp_37_biodiv_pressure_overlap_25km.xlsx"))

dist_50_ov <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp_37_biodiv_pressure_overlap_50km.xlsx"))


dist_10_ov <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp_37_biodiv_pressure_overlap_10km.xlsx"))


#----------------------------------------------------------#
# RCP 2.1
#----------------------------------------------------------#
# tertile distribution in border regions 
dist_25 <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp2620_border_tertile_pct_25km.xlsx"))

dist_50 <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp2620_border_tertile_pct_50km.xlsx"))


dist_10 <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp2620_border_tertile_pct_10km.xlsx"))


# overlap with high biodiversity
dist_25_ov <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp2620_biodiv_pressure_overlap_25km.xlsx"))

dist_50_ov <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp2620_biodiv_pressure_overlap_50km.xlsx"))


dist_10_ov <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Output/priority_indices/dataframes/rcp2620_biodiv_pressure_overlap_10km.xlsx"))


# table for tertile distributions 

table_tertile_distr <- bind_rows(dist_10,dist_25,dist_50)
library(dplyr)
library(flextable)

table_tertile_distr <- bind_rows(
  `10` = dist_10,
  `25` = dist_25,
  `50` = dist_50,
  .id = "buffer_km"
) |>
  mutate(
    buffer_km = as.integer(buffer_km),
    variable = recode(variable, HFI = "Human Footprint Index"),
    variable = factor(
      variable,
      levels = c(
        "Biodiversity importance",
        "Human Footprint Index",
        "Temperature velocity"
      )
    )
  ) |>
  arrange(variable, buffer_km) |>
  select(variable, buffer_km, pct_high, pct_medium, pct_low, n_valid_cells)

group_ends <- which(!duplicated(table_tertile_distr$variable, fromLast = TRUE))

ft <- flextable(table_tertile_distr) |>
  set_header_labels(
    variable = "Indicator",
    buffer_km = "Buffer distance (km)",
    pct_high = "High",
    pct_medium = "Medium",
    pct_low = "Low",
    n_valid_cells = "Classified cells (n)"
  ) |>
  add_header_row(
    values = c("", "", "Share of classified cells (%)", ""),
    colwidths = c(1, 1, 3, 1)
  ) |>
  theme_booktabs() |>
  colformat_double(j = c("pct_high", "pct_medium", "pct_low"), digits = 1) |>
  colformat_int(j = "n_valid_cells", big.mark = ",") |>
  align(j = 2:6, align = "right", part = "body") |>
  align(j = 3:5, align = "center", part = "header") |>
  merge_v(j = "variable") |>
  valign(j = "variable", valign = "top") |>
  hline(
    i = head(group_ends, -1),
    border = officer::fp_border(color = "#C7C7C7", width = 0.5)
  ) |>
  set_caption(
    "Table Sx. Distribution of biodiversity, human footprint and temperature velocity tertiles within international border buffers in the HKH region."
  )  |>
  fontsize(size = 9, part = "footer") |>
  autofit()

ft

writexl::write_xlsx(
  list("Tertile distribution" = table_tertile_distr),
  path = file.path(
    data_storage_path,
    "MS_FIG_TABL/Tables/Table_Sx_border_tertile_distribution.xlsx"
  )
)

flextable::save_as_docx(
  ft,
  path = file.path(
    data_storage_path,
    "MS_FIG_TABL",
    "Table_Sx_border_tertile_distribution.docx"
  )
)



# table overlap with high biodiversity areas 

table_overlap_biodiv <- bind_rows(
  `10` = dist_10_ov,
  `25` = dist_25_ov,
  `50` = dist_50_ov,
  .id = "buffer_km"
) |>
  mutate(across(starts_with("pct_"), ~ round(.x, digits = 1))) 

writexl::write_xlsx(
  list("Overlap high biodiv" = table_overlap_biodiv),
  path = file.path(
    data_storage_path,
    "MS_FIG_TABL/Tables/Table_Sx_border_overlap_biodiv.xlsx"
  )
)
