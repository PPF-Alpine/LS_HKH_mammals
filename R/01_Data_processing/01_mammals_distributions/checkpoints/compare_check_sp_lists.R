
# compare lists and do cross checkhs of missing species 

species_list <- readxl::read_excel(paste0(data_storage_path,"Datasets/species_list/HKH_mammal_list/assessment_hkh_mammals_09082025_LS.xlsx"))|>
  rename(species=sciname)
endemism <- read.csv(paste0(data_storage_path, "Datasets/species_list/species_endemism/total_species_endemism.csv"))|>
  select(-average_min_elevation,-average_max_elevation)
non_gmba <-  readxl::read_excel(paste0(data_storage_path,"Datasets/species_list/HKH_mammal_list/hkh_mammals_missing_filtered.xlsx"))|>
  rename(species=sciname)|>
  rename(total_area_km2=total_range_km2.x)|>
  rename(pct_in_HKH_area = percent_overlap_hkh.x)

head(non_gmba)

data.frame(
  dataset = c("species_list", "endemism", "non_gmba"),
  unique_species = c(
    n_distinct(species_list$species),
    n_distinct(endemism$species),
    n_distinct(non_gmba$species)
  )
)



endemism_dups <- endemism|>
  count(species)|>
  filter(n > 1)

non_gmba_dups <- non_gmba|>
  count(species)|>
  filter(n > 1)


sp1 <- unique(species_list$species)
sp2 <- unique(endemism$species)
sp3 <- unique(non_gmba$species)


setdiff(sp1, sp2)   # in species_list but not endemism
setdiff(sp2, sp1)   # in endemism but not species_list


setdiff(sp1, sp3)
setdiff(sp3, sp1)


comparison <- data.frame(
  species = sort(unique(c(sp1, sp2, sp3)))
)|>
  mutate(
    in_species_list = species %in% sp1,
    in_endemism = species %in% sp2,
    in_non_gmba = species %in% sp3
  )

head(comparison)


# check species endemism = FALSE and non gmba = FALSE
head(species_list)

full_species <- species_list |>
  full_join(endemism, by = "species")|>
  full_join(non_gmba, by = c("species", "pct_in_HKH_area", "total_area_km2"))|>
  distinct() |>
  select(-overlap_km2.x,-geometry,-overlap_km2.y,-total_range_km2.y,-percent_overlap_hkh.y)|>
  filter(pct_in_HKH_area > 1)|>
  left_join(comparison,by="species")

writexl::write_xlsx(full_species,
                    (paste0(data_storage_path,"Datasets/species_list/HKH_mammal_list/full_species_LS.xlsx")))


length(unique(full_species$species))



## which ones dont have raster files ?? 

species <- unique(full_species$species)

# List raster files
raster_files <- list.files(
  file.path(data_storage_path, "Datasets/species_list/rasterfiles"),
  pattern = "_elev_masked\\.tif$",
  full.names = FALSE
)

# Extract species names from filenames
raster_species <- gsub("_elev_masked\\.tif$", "", raster_files)
raster_species <- gsub("_", " ", raster_species)

# Species that have a raster 
species_with_raster <- species[species %in% raster_species]

# Species without a raster
species_without_raster <- species[!species %in% raster_species]

length(species_with_raster)
length(species_without_raster)

species_without_raster <- as.data.frame(species_without_raster)|>
  rename(species = species_without_raster)

#️ ➡️ get the rasters and IUCN data for these species and check if they are in any of the national red list 


