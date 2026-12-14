#' Filter a lazy xql query by a bounding box that may cross a longitude seam
#'
#' Like [xql_filter_bbox()], but `lonlim` may wrap: when `lonlim[1] >
#' lonlim[2]` the selection is the union of the two disjoint native ranges
#' `[lonlim[1], domain[2]]` and `[domain[1], lonlim[2]]`, so no row is selected
#' twice. Coordinates are neither normalized nor reprojected; `domain` states
#' the native longitude range (for example `c(-180, 180)` or `c(0, 360)`).
#'
#' All bounds are inclusive. Seam endpoints are ordinary stored values: if the
#' domain ends are the same meridian and both are stored, each stored row is
#' selected only when its own coordinate is in range. `lonlim` must lie within
#' `domain` (no clipping), and wrapping is defined solely by
#' `lonlim[1] > lonlim[2]`. Fractional bounds on integer axes are snapped
#' inward as in [xql_filter_bbox()], preserving chunk pruning.
#'
#' @inheritParams xql_filter_bbox
#' @param lon_col,lat_col Distinct names of the longitude and latitude columns.
#' @param lonlim Numeric length two; may wrap when lower exceeds upper.
#' @param latlim Numeric length two, lower to upper.
#' @param domain Numeric length two, lower to upper: the native longitude domain.
#' @return A filtered lazy xql table.
#' @export
xql_filter_longitude_bbox <- function(x, lon_col, lat_col, lonlim, latlim, domain) {
  if (!inherits(x, "tbl_xql_connection")) {
    stop("`x` must be a lazy xql table.", call. = FALSE)
  }
  ok <- function(b) is.vector(b, mode = "numeric") && length(b) == 2L && all(is.finite(b))
  if (!ok(domain) || domain[[1L]] >= domain[[2L]]) {
    stop("`domain` must contain finite numeric bounds in increasing order.", call. = FALSE)
  }
  if (!ok(lonlim) || any(lonlim < domain[[1L]] | lonlim > domain[[2L]])) {
    stop("`lonlim` must contain finite numeric bounds within `domain`.", call. = FALSE)
  }
  wrapped <- lonlim[[1L]] > lonlim[[2L]]
  if (!wrapped) {
    return(xql_filter_bbox(x, lon_col, lat_col, lonlim, latlim))
  }
  # Validates columns and latlim; the placeholder interval is replaced below.
  xql_filter_bbox(x, lon_col, lat_col, domain, latlim)

  integer <- bbox_integer_axes(x, c(lon_col, lat_col))
  lo <- bbox_sql_bounds(c(lonlim[[1L]], domain[[2L]]), integer[[1L]])
  hi <- bbox_sql_bounds(c(domain[[1L]], lonlim[[2L]]), integer[[1L]])
  lat <- bbox_sql_bounds(latlim, integer[[2L]])
  lon <- dplyr::sym(lon_col)
  dplyr::filter(
    x,
    !!lon >= !!lo[[1L]] | !!lon <= !!hi[[2L]],
    !!dplyr::sym(lat_col) >= !!lat[[1L]],
    !!dplyr::sym(lat_col) <= !!lat[[2L]]
  )
}
