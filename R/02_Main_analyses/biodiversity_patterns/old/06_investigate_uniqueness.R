library(terra)
library(Matrix)
library(dplyr)
library(ggplot2)

source(here::here("R/00_Config_file.R"))

       
# ------------------------------------------
# Investigate LCBD / uniqueness results
# ------------------------------------------


grid_lcbd <- readRDS(
  file.path(data_storage_path,
            "Output/uniqueness/grid_lcbd_HKH_new.rds"))

grid_lcbd$row_id <- seq_len(nrow(grid_lcbd))


comm_sparse <- readRDS(
  file.path(data_storage_path,
            "Output/community_matrix/comm_sparse_HKH_new.rds")
)


# REF rast is Ch_2_HKH_mammals\Datasets\DEM_HKH\cell_id_HKH.tif



get_species_by_cell(11733996 )

# ------------------------------------------
# top 20 cells 
# ------------------------------------------


top_lcbd <- grid_lcbd |>
  arrange(desc(LCBD)) |>
  slice(1:20)

top_lcbd[, c("cell", "x", "y", "richness", "LCBD", "LCBD_pct")]

top_lcbd_species <- lapply(top_lcbd$cell, get_species_by_cell_id)
names(top_lcbd_species) <- top_lcbd$cell

top_lcbd_species

# ------------------------------------------
# top 20 cells with higher than x richness
# ------------------------------------------

top_lcbd_rich <- grid_lcbd |>
  filter(richness > 2) |>
  arrange(desc(LCBD)) |>
  slice(1:20)

top_lcbd_rich[, c("cell", "x", "y", "richness", "LCBD", "LCBD_pct")]

top_lcbd_rich5_species <- lapply(top_lcbd_rich$cell, get_species_by_cell_id)
names(top_lcbd_rich5_species) <- top_lcbd_rich$cell

top_lcbd_rich5_species

# =========================================================
# 4. Species + occupancy for each richness > 5 top cell
# =========================================================

top_lcbd_rich5_species_table <- bind_rows(
  lapply(seq_len(nrow(top_lcbd_rich5)), function(j) {
    
    cell_id <- top_lcbd_rich5$cell[j]
    species <- get_species_by_cell_id(cell_id)
    
    tibble(
      cell = cell_id,
      x = top_lcbd_rich5$x[j],
      y = top_lcbd_rich5$y[j],
      richness = top_lcbd_rich5$richness[j],
      LCBD = top_lcbd_rich5$LCBD[j],
      species = species,
      occupancy = as.numeric(species_occupancy[species])
    )
  })
)

top_lcbd_rich5_species_table |>
  arrange(cell, occupancy)
