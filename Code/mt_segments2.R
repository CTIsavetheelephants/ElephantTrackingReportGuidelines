# Converts a move2 object into an sfc of LINESTRING segments, one per
# consecutive pair of GPS fixes within the same track.
#
# The quasiquotation (!!!syms(...)) is needed to reference the geometry and
# track-id columns by their names stored in the move2 attributes, rather than
# hard-coding column names that may differ across datasets.
#
# The c(diff(...) == 0, FALSE) flag marks rows where the next fix belongs to
# the same individual; the trailing FALSE ensures the last fix of each track
# is never connected to the first fix of the next track.
mt_segments2 <- function(xme) {
  xme |>
    mutate(
      nexmet_location  = lead(!!!syms(attr(xme, "sf_column"))),
      segment_column   = st_sfc((!!!syms(attr(xme, "sf_column")))),
      numeric_track_id = (!!!syms(attr(xme, "track_id_column"))),
      numeric_track_id = if (is.numeric(.data$numeric_track_id)) {
        .data$numeric_track_id
      } else if (is.factor(.data$numeric_track_id)) {
        as.numeric(.data$numeric_track_id)
      } else {
        as.numeric(as.factor(.data$numeric_track_id))
      },
      s = c(diff(.data$numeric_track_id) == 0, FALSE),
      segment_column = replace(
        .data$segment_column, .data$s,
        st_cast(
          do.call(st_sfc, c(
            list(crs = st_crs(xme)),
            mapply(c,
                   .data$segment_column[.data$s],
                   .data$nexmet_location[.data$s],
                   SIMPLIFY = FALSE)
          )),
          "LINESTRING"
        )
      )
    ) |>
    pull(.data$segment_column)
}
