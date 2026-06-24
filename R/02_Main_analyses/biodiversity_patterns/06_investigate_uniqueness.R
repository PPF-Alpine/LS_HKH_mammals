# =========================================================
# Investigate LCBD / uniqueness results
# =========================================================

library(dplyr)
library(Matrix)
library(tibble)

stopifnot(nrow(comm_sparse) == nrow(grid_lcbd))

# helper: species by row index
get_species_by_row <- function(row_id) {
  species_idx <- which(as.vector(comm_sparse[row_id, ]) > 0)
  colnames(comm_sparse)[species_idx]
}

# helper: species by original cell ID
get_species_by_cell_id <- function(cell_id) {
  row_id <- match(cell_id, grid_lcbd$cell)
  
  if (is.na(row_id)) {
    return(character(0))
  }
  
  get_species_by_row(row_id)
}

# species occupancy across all cells
species_occupancy <- Matrix::colSums(comm_sparse)

species_occurrence <- colSums(comm_sparse)
mean_lcbd_species <- apply(
  comm_sparse,
  2,
  function(x) mean(grid_lcbd$LCBD[x == 1])
)
# =========================================================
# 1. Absolute most unique cell
# =========================================================

i_max <- which.max(grid_lcbd$LCBD)

most_unique_cell <- grid_lcbd[i_max, ]

species_most_unique <- get_species_by_row(i_max)

most_unique_cell
species_most_unique

tibble(
  species = species_most_unique,
  occupancy = species_occupancy[species_most_unique]
) |>
  arrange(occupancy)

# check richness consistency
c(
  stored_richness = grid_lcbd$richness[i_max],
  actual_richness = Matrix::rowSums(comm_sparse)[i_max],
  n_species_found = length(species_most_unique)
)

# =========================================================
# 2. Top 20 LCBD cells overall
# =========================================================

top_lcbd <- grid_lcbd |>
  arrange(desc(LCBD)) |>
  slice(1:20)

top_lcbd[, c("cell", "x", "y", "richness", "LCBD", "LCBD_pct")]

top_lcbd_species <- lapply(top_lcbd$cell, get_species_by_cell_id)
names(top_lcbd_species) <- top_lcbd$cell

top_lcbd_species

# =========================================================
# 3. Top 20 LCBD cells with richness > 5
# =========================================================

top_lcbd_rich5 <- grid_lcbd |>
  filter(richness > 5) |>
  arrange(desc(LCBD)) |>
  slice(1:20)

top_lcbd_rich5[, c("cell", "x", "y", "richness", "LCBD", "LCBD_pct")]

top_lcbd_rich5_species <- lapply(top_lcbd_rich5$cell, get_species_by_cell_id)
names(top_lcbd_rich5_species) <- top_lcbd_rich5$cell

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
