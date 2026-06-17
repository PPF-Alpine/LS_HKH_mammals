# function 1: by cell ID
get_species_by_cell_id <- function(cell_id) {
  
  row_id <- match(cell_id, grid_info_final$cell)
  
  if (is.na(row_id)) {
    message("Cell ID not found in community matrix.")
    return(character(0))
  }
  
  colnames(comm_sparse)[which(comm_sparse[row_id, ] > 0)]
}

# function 2: by coordinates
get_species_by_xy <- function(x, y) {
  
  cell_id <- terra::cellFromXY(template, cbind(x, y))
  
  if (is.na(cell_id)) {
    message("Coordinates outside raster.")
    return(character(0))
  }
  
  get_species_by_cell_id(cell_id)
}