
# to investigate lcbd results 
get_species_by_cell <- function(cell_id) {
  
  row_id <- match(cell_id, grid_lcbd$cell)
  
  cell_comm <- comm_sparse[row_id, ]
  species_idx <- which(cell_comm != 0)
  
  data.frame(
    cell = cell_id,
    row_id = row_id,
    x = grid_lcbd$x[row_id],
    y = grid_lcbd$y[row_id],
    richness = grid_lcbd$richness[row_id],
    species = colnames(comm_sparse)[species_idx]
  )
}