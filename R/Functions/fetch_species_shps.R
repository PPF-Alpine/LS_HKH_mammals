# fetch the shps for all species
fetch_one <- function(sci) {
  message("Processing species: ", sci)
  tryCatch({
    x <- get_mdd_map(sci)
    x$sciname <- sci
    message("  ✔ Successfully processed: ", sci)
    return(x)
  }, error = function(e) {
    msg <- conditionMessage(e)
    message("  ✖ Error for species: ", sci, " — ", msg)
    # --- NEW: record error ---
    error_log <<- bind_rows(error_log, tibble(sciname = sci, error_msg = msg))
    return(NULL)
  })
}



# Safe union function that returns NA geometry if both attempts fail
safe_union <- function(g) {
  tryCatch(
    {
      st_make_valid(st_union(g))
    },
    error = function(e1) {
      tryCatch(
        st_make_valid(st_buffer(g, 0)),
        error = function(e2) {
          # return NA geometry if both fail
          st_sfc(st_geometrycollection(), crs = st_crs(g))
        }
      )
    }
  )
}
