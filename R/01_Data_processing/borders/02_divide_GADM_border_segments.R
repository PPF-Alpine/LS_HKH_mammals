library(sf)
library(dplyr)
library(purrr)

#----------------------------------------------------------#
# read in the cleaned shp
#----------------------------------------------------------#

pairwise_borders <- st_read(
  file.path(
    data_storage_path,
    "Datasets/GADM/pairwise_borders_FINAL.shp"
  ))

x11()
plot(pairwise_borders)

#---------------------------------------------#
# divide into border segments 
#---------------------------------------------#

# Use the projected CRS in metres defined earlier
pairwise_borders <- pairwise_borders |>
  st_transform(crs_hkh)

# Each feature must be a continuous LINESTRING
stopifnot(
  all(st_geometry_type(pairwise_borders) == "LINESTRING")
)

#---------------------------------------------#
# Split borders into sections up to 100 km
#---------------------------------------------#

border_segments <- map_dfr(
  seq_len(nrow(pairwise_borders)),
  function(i) {
    
    border <- pairwise_borders[i, ]
    line <- st_geometry(border)
    length_m <- as.numeric(st_length(line))
    
    if (!is.finite(length_m) || length_m <= 0) return(NULL)
    
    starts <- seq(0, length_m, by = 100000)
    starts <- starts[starts < length_m]
    ends <- pmin(starts + 100000, length_m)
    
    pieces <- map2(
      starts,
      ends,
      ~ lwgeom::st_linesubstring(
        line,
        from = .x / length_m,
        to = .y / length_m
      )
    )
    
    # Repeat attributes for each segment
    attributes <- st_drop_geometry(border)[
      rep(1, length(pieces)), ,
      drop = FALSE
    ]
    
    st_sf(
      attributes,
      seg_part = seq_along(pieces),
      geometry = do.call(c, pieces)
    )
  }
) |>
  mutate(
    seg_id = row_number(),
    len_km = as.numeric(st_length(geometry)) / 1000
  )

# Inspect
summary(border_segments$len_km)
x11()
plot(border_segments$geometry)

#---------------------------------------------#
# buffer around the full lenghts of borders
#---------------------------------------------#

border_buffer_10 <- st_sf(
  geometry = st_buffer(
    st_union(st_geometry(pairwise_borders)),
    dist = 10000
  )
)

border_buffer_30 <- st_sf(
  geometry = st_buffer(
    st_union(st_geometry(pairwise_borders)),
    dist = 30000
  )
)

x11()
plot(border_buffer_10$geometry)

#---------------------------------------------#
# buffer around each segment
#---------------------------------------------#

# 10 km 
segment_buffers_10 <- st_buffer(
  border_segments,
  dist = 10000,
  endCapStyle = "FLAT"  # controls end of border buffers
)

# 30 km 
segment_buffers_30 <- st_buffer(
  border_segments,
  dist = 30000,
  endCapStyle = "FLAT"  # controls end of border buffers
)


#----------------------------------------------------------#
# save border segments 
#----------------------------------------------------------#
st_write(
  border_segments,
  file.path(data_storage_path, "Datasets/GADM/border_segments_GADM.shp"),
  delete_layer = TRUE
)


st_write(
  border_buffer_10,
  file.path(data_storage_path, "Datasets/GADM/border_buffer_10_GADM.shp"),
  delete_layer = TRUE
)

st_write(
  border_buffer_30,
  file.path(data_storage_path, "Datasets/GADM/border_buffer_30_GADM.shp"),
  delete_layer = TRUE
)

st_write(
  segment_buffers_10,
  file.path(data_storage_path, "Datasets/GADM/segment_buffers_10_GADM.shp"),
  delete_layer = TRUE
)

st_write(
  segment_buffers_30,
  file.path(data_storage_path, "Datasets/GADM/segment_buffers_30_GADM.shp"),
  delete_layer = TRUE
)


