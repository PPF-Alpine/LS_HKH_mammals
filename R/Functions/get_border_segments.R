#---------------------------------------------#
# split into xkm long segments
#---------------------------------------------#

split_line_100km <- function(line, segment_length = 100000, crs = st_crs(borders_hkh_sf)) {
  
  line <- st_sfc(line, crs = crs)
  total_length <- as.numeric(st_length(line))
  
  starts <- seq(0, total_length, by = segment_length)
  ends   <- pmin(starts + segment_length, total_length)
  
  segs <- map2(starts, ends, function(s, e) {
    if (e <= s) return(NULL)
    lwgeom::st_linesubstring(line, from = s / total_length, to = e / total_length)
  })
  
  segs <- segs[!sapply(segs, is.null)]
  
  # make sure each segment is its own feature row
  segs_sf <- do.call(rbind, lapply(seq_along(segs), function(i) {
    st_sf(seg_part = i, geometry = segs[[i]])
  }))
  
  segs_sf
}
