#---------------------------------------------#
# create side-specific buffers
#---------------------------------------------#

make_border_sides_pair <- function(border_row, countries_hkh, border_buffer) {
  
  seg_id <- border_row$seg_id
  ctry_a <- border_row$country_a
  ctry_b <- border_row$country_b
  
  buf <- border_buffer |> 
    filter(seg_id == !!seg_id)
  
  poly_a <- countries_hkh |> 
    filter(name == ctry_a)
  
  poly_b <- countries_hkh |> 
    filter(name == ctry_b)
  
  side_a <- st_intersection(buf, poly_a) |>
    mutate(
      seg_id = seg_id,
      country = ctry_a,
      side = "a"
    )
  
  side_b <- st_intersection(buf, poly_b) |>
    mutate(
      seg_id = seg_id,
      country = ctry_b,
      side = "b"
    )
  
  bind_rows(side_a, side_b)
}