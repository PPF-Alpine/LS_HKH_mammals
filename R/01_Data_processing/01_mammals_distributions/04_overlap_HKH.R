library(terra)
library(dplyr)
library(stringr)
library(purrr)
library(tibble)

source(here::here("R/00_Config_file.R"))

#----------------------------------------------------------#
# load species list and HKH template
#----------------------------------------------------------#

species_list <- readxl::read_excel(
  file.path(
    data_storage_path,
    "Datasets/species_list/HKH_mammal_list/species_list_HKH_mammals_clean.xlsx")) |>
  rename(sciname = species)

template <- rast(
  file.path(data_storage_path, "Datasets/DEM_HKH/DEM_HKH.tif"))

# Calculate HKH grid-cell areas once
hkh_cell_area <- cellSize(template, unit = "km")

#----------------------------------------------------------#
#  get raster for each species in the  list
#----------------------------------------------------------#

files <- list.files(
  file.path(data_storage_path, "Datasets/species_list/rasterfiles"),
  pattern = "\\.tif$",
  full.names = TRUE
)

raster_files <- tibble(
  file = files,
  sciname = basename(files) |>
    tools::file_path_sans_ext() |>
    str_extract("^[^_]+_[^_]+") |>
    str_replace_all("_", " ")) |>
  filter(sciname %in% species_list$sciname) |>
  distinct(sciname, .keep_all = TRUE)

# check if there are species without a matching raster
missing_rasters <- species_list |>
  distinct(sciname) |>
  anti_join(raster_files |> select(sciname), by = "sciname")

missing_rasters

message(
  nrow(raster_files), " species will be processed; ",
  nrow(missing_rasters), " species have no matching raster.")

#----------------------------------------------------------#
# full-range and HKH range per species
#----------------------------------------------------------#

res <- map2_dfr(
  raster_files$file,
  raster_files$sciname,
  function(fp, sci) {
    
    message("Processing: ", sci)
    
    r <- rast(fp)
    
    # elevationally refined range before clipping to HKH
    total_cells <- global(r, "sum", na.rm = TRUE)[1, 1]
    
    total_area <- global(
      r * cellSize(r, unit = "km"),
      "sum",
      na.rm = TRUE
    )[1, 1]
    
    # aligns species raster to the HKH template
    if (!same.crs(r, template)) {
      r_hkh <- project(r, template, method = "near")
    } else {
      r_hkh <- resample(r, template, method = "near")
    }
    
    # 
    r_hkh <- mask(r_hkh, template)
    
    hkh_cells <- global(r_hkh, "sum", na.rm = TRUE)[1, 1]
    
    hkh_area <- global(
      r_hkh * hkh_cell_area,
      "sum",
      na.rm = TRUE
    )[1, 1]
    
    tibble(
      species = sci,
      total_cells,
      hkh_cells,
      total_area_km2 = total_area,
      hkh_area_km2 = hkh_area,
      pct_in_HKH_area = if (total_area > 0) {
        100 * hkh_area / total_area
      } else {
        NA_real_
      }
    )
  }
)

#----------------------------------------------------------#
# save results to metadata folder
#----------------------------------------------------------#

out_path <- file.path(
  data_storage_path,
  "Datasets/species_list/species_metadata/hkh_mammals_area.csv")

#dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)

readr::write_csv(res, out_path)
