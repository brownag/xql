#' Mask a grid by a polygon in native coordinates
#'
#' Applies an inclusive SQL bounding box first, then materializes the bounded
#' grid and tests cell centers in R using planar `sf` predicates. Centers on
#' polygon boundaries, including hole boundaries, are retained. Centers inside
#' holes or outside the polygon are masked with `NA`.
#'
#' The polygon must already use the grid's native coordinates. CRS metadata
#' is ignored; reprojection and polygons crossing a coordinate seam are
#' unsupported. The query must meet the grid requirements of [xql_as_stars()].
#'
#' @param x A lazy xql table, such as a query built from [xql_open()].
#' @param x_col,y_col Distinct names of the numeric grid dimensions.
#' @param polygon An `sf`, `sfc`, or `sfg` object containing valid, nonempty
#'   XY POLYGON or MULTIPOLYGON geometry with finite coordinates.
#' @return A materialized `stars` grid with the bounded axes and existing
#'   missing values preserved. If all bounded centers fall outside the
#'   polygon, all values are masked. If the bounding box selects no centers,
#'   the function errors.
#' @export
xql_filter_spatial <- function(x, x_col, y_col, polygon) {
  if (!inherits(x, "tbl_xql_connection")) {
    stop("`x` must be a lazy xql table.", call. = FALSE)
  }
  if (!requireNamespace("sf", quietly = TRUE)) {
    stop("Package 'sf' is required.", call. = FALSE)
  }

  if (inherits(polygon, "sf")) {
    polygon <- sf::st_geometry(polygon)
  }
  if (inherits(polygon, "sfg")) {
    polygon <- sf::st_sfc(polygon)
  }
  polygon_error <- "`polygon` must contain valid, nonempty XY POLYGON or MULTIPOLYGON geometry with finite coordinates."
  if (!inherits(polygon, "sfc") || !length(polygon) ||
      !all(sf::st_geometry_type(polygon) %in% c("POLYGON", "MULTIPOLYGON")) ||
      !all(vapply(polygon, inherits, logical(1), "XY")) ||
      !all(is.finite(unlist(polygon))) || any(sf::st_is_empty(polygon))) {
    stop(polygon_error, call. = FALSE)
  }
  # An unset CRS gives planar predicates without changing the session's s2 setting.
  polygon <- sf::st_set_crs(polygon, NA)
  if (!all(sf::st_is_valid(polygon) %in% TRUE)) {
    stop(polygon_error, call. = FALSE)
  }

  bounds <- sf::st_bbox(polygon)
  bounded <- xql_filter_bbox(x, x_col, y_col,
                             as.numeric(bounds[c("xmin", "xmax")]),
                             as.numeric(bounds[c("ymin", "ymax")]))
  axes <- c(x_col, y_col)
  conn <- dbplyr::remote_con(bounded)
  result <- DBI::dbSendQuery(conn, as.character(dbplyr::remote_query(bounded)))
  on.exit(DBI::dbClearResult(result))
  # Inherited chunking can fail during coordinate discovery on filtered grids.
  ds <- result@state$query$to_dataset(chunks = NULL)
  py <- reticulate::import_builtins(convert = FALSE)
  sizes <- reticulate::py_to_r(py$dict(ds$sizes))
  if (!all(axes %in% names(sizes))) {
    stop("`x_col` and `y_col` must name grid dimensions.", call. = FALSE)
  }
  if (any(unlist(sizes) == 0L)) {
    stop("The polygon bounding box selected no cell centers.", call. = FALSE)
  }

  grid <- xql_dataset_to_stars(ds)
  axis_positions <- match(axes, names(dim(grid)))
  centers <- lapply(axes, function(axis) {
    as.vector(reticulate::py_to_r(ds$coords[[axis]]$values))
  })
  # Interval midpoints can shift on irregular or unordered coordinates.
  for (i in seq_along(axes)) {
    axis <- axes[[i]]
    reported <- stars::st_get_dimension_values(grid, axis, center = TRUE)
    if (!isTRUE(all.equal(reported, centers[[i]]))) {
      grid <- stars::st_set_dimensions(grid, axis, values = centers[[i]], point = TRUE)
    }
  }
  points <- expand.grid(x = centers[[1L]], y = centers[[2L]], KEEP.OUT.ATTRS = FALSE)
  points <- sf::st_as_sf(points, coords = c("x", "y"))
  inside <- lengths(sf::st_intersects(points, polygon)) > 0L

  # Put XY first so the same mask repeats over every other dimension.
  permutation <- c(axis_positions, setdiff(seq_along(dim(grid)), axis_positions))
  values <- aperm(grid[[1L]], permutation)
  values[!rep_len(inside, length(values))] <- NA
  grid[[1L]] <- aperm(values, order(permutation))
  stars::st_set_dimensions(grid, xy = axes)
}
