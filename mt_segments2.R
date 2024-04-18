mt_segments2 <- function(xme) {
  sfc_segments <- xme |>
    mutate(
      nexmet_location = lead(
        !!!syms(attr(xme, "sf_column")) # If problem see default argument
      ),
      segment_column = st_sfc((!!!syms(attr(xme, "sf_column")))),
      numeric_track_id = (!!!syms(attr(xme, "track_id_column"))),
      numeric_track_id = if (is.numeric(.data$numeric_track_id)) {
        .data$numeric_track_id
      } else {
        if (is.factor(.data$numeric_track_id)) {
          as.numeric(.data$numeric_track_id)
        } else {
          as.numeric(as.factor(.data$numeric_track_id))
        }
      },
      s = c(diff(.data$numeric_track_id) == 0, FALSE),
      segment_column = replace(.data$segment_column, .data$s, st_cast(
        do.call(st_sfc, c(
          list(crs = st_crs(xme)),
          mapply(c, .data$segment_column[.data$s],
                 .data$nexmet_location[.data$s],
                 SIMPLIFY = FALSE
          )
        )), "LINESTRING"
      ))
    ) |>
    pull(.data$segment_column)
  sfc_segments
}
