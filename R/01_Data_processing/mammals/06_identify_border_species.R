
#---------------------------------------------#
# identify border species 
#---------------------------------------------#


# 
library(sf)
library(terra)
library(dplyr)
library(purrr)
library(tidyr)
library(rnaturalearth)


# Load configuration file
source(here::here("R/00_Config_file.R"))
#---------------------------------------------#
# get border segments
#---------------------------------------------#

# border <- sf::st_read(paste0(data_storage_path, "Output/transboundary/full_borderlenght_countrypairs_HKH.gpkg"))
border <- sf::st_read(paste0(data_storage_path, "Output/transboundary/borders_segments_100_countrypairs_HKH.gpkg"))

# ➡️ better use border segments ? 

plot(border$geom)

#---------------------------------------------#
# create buffer around segments
#---------------------------------------------#
# Projected CRS: WGS 84 / Equal Earth Greenwich
border_m <- st_transform(border, 8857) # Equal Earth, meters

# create 10 km buffer
border_buffer <- st_buffer(border_segments_m, dist = 10000)



buffer_dist <- 10000  # meters = 10km 

border_buffer <- st_buffer(border, dist = buffer_dist)
plot(border_buffer$geom)

#---------------------------------------------#
# get species list and raster files
#---------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/full_species_LS.xlsx")
)

target_species <- unique(species_list$species)
target_keys <- str_replace_all(target_species, " ", "_")

in_dir <- file.path(data_storage_path, "Datasets", "species_list", "rasterfiles")

files <- list.files(
  in_dir,
  pattern = "_elev_masked\\.tif$",
  full.names = TRUE
)

# keep only rasters matching species list
file_species_keys <- tools::file_path_sans_ext(basename(files)) |>
  str_remove("_elev_masked$")

files_subset <- files[file_species_keys %in% target_keys]

message("Found ", length(files_subset), " rasters for target species.")


#---------------------------------------------#
# extract species present in border buffer 
#---------------------------------------------#

# test 
# files_subset <- files_subset[1:10]

presence_long <- purrr::map_dfr(
  files_subset,
  extract_species_presence,
  border_buffer_sf = border_buffer
)

presence_wide <- presence_long |>
  select(species, buffer_id, presence) |>
  pivot_wider(
    names_from = buffer_id,
    values_from = presence,
    names_prefix = "border_id_"
  )|>
  mutate(
    border = ifelse(
      rowSums(across(starts_with("border_id_"))) > 0,
      "yes",
      "no"
    )
  )


sum(presence_wide$border == "yes")

#---------------------------------------------#
# write to xlsx 
#---------------------------------------------#

writexl::write_xlsx(presence_wide,
                    (paste0(data_storage_path,"Output/transboundary/border_species/presence_wide_border_segments_species.xlsx")))


