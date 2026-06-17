
#---------------------------------------------#
# load files
#---------------------------------------------#

species_list <- readxl::read_excel(
  file.path(data_storage_path, "Datasets/species_list/HKH_mammal_list/species_list_updated.xlsx")
)

border <- readxl::read_excel(
  file.path(data_storage_path, "Output/transboundary/border_species/presence_wide_border_segments_species.xlsx")
)

transb <- readxl::read_excel(
  file.path(data_storage_path, "Output/transboundary/border_species/transboundary_species_segments.xlsx")
)


#---------------------------------------------#
# get border species 
#---------------------------------------------#
species_border_long <- border |>
  pivot_longer(
    cols = starts_with("border_id_"),
    names_to = "border_id",
    values_to = "presence"
  ) |>
  mutate(
    seg_id = as.integer(str_remove(border_id, "border_id_")),
    border = if_else(presence > 0, "yes", "no")
  ) |>
  filter(border == "yes") |>
  distinct(species, seg_id, border)

species_border <- species_border_long |>
  group_by(species) |>
  summarise(
    border = "yes",
    seg_ids = paste(sort(unique(seg_id)), collapse = ","),
    n_borders = n_distinct(seg_id),
    .groups = "drop"
  )


#---------------------------------------------#
# get transboundary speciees 
#---------------------------------------------#
species_transboundary_long <- transb |>
  filter(transboundary == "yes") |>
  distinct(species, seg_id) |>
  mutate(transboundary = "yes")

species_transboundary <- species_transboundary_long |>
  group_by(species) |>
  summarise(
    transboundary = "yes",
    seg_ids = paste(sort(unique(seg_id)), collapse = ","),
    n_transboundary_borders = n_distinct(seg_id),
    .groups = "drop"
  )

#---------------------------------------------#
# nubmers for results section 
#---------------------------------------------#
# how many species total 
species_list|>
  distinct(species)|>
  nrow()

# how many orders
species_list|>
  distinct(order)|>
  nrow()

# how many border species (within 10km buffer)
species_border|>
  distinct(species)|>
  nrow()

416/552
# how many transboundary species 
species_transboundary|>
  distinct(species)|>
  nrow()

402/416
