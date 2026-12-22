#' Mask a grid by a polygon in native coordinates
#'
#' Applies an inclusive SQL bounding box first, then materializes the bounded
#' grid and tests cell centers in R using planar `sf` predicates. Centers on
#' polygon boundaries, including hole boundaries, are retained. Centers inside
#' holes or outside the polygon are masked with `NA`.
#'
#' The polygon must already use the grid's native coordinates. If both the
#' polygon and the grid carry a CRS and they differ, the function errors;
#' reprojection and polygons crossing a coordinate seam are unsupported. The
#' query must meet the grid requirements of [xql_as_stars()].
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
  polygon_crs <- sf::st_crs(polygon)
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
  # Check the CRS from a zero-row query, which carries the grid's metadata,
  # before reading any cells.
  if (!is.na(polygon_crs)) {
    template <- xql_query_to_dataset(utils::head(bounded, 0L))
    variables <- reticulate::py_to_r(reticulate::import_builtins()$list(template$data_vars))
    grid_crs <- if (length(variables) == 1L) {
      xql_dataset_crs(template, variables[[1L]])
    } else {
      sf::st_crs(NA)
    }
    if (!is.na(grid_crs) && polygon_crs != grid_crs) {
      stop("`polygon` and the grid use different CRSs; reproject `polygon` to the grid's CRS first.",
           call. = FALSE)
    }
  }
  ds <- xql_query_to_dataset(bounded)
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
    stars::st_get_dimension_values(grid, axis, center = TRUE)
  })
  points <- expand.grid(x = centers[[1L]], y = centers[[2L]], KEEP.OUT.ATTRS = FALSE)
  points <- sf::st_as_sf(points, coords = c("x", "y"))
  inside <- lengths(sf::st_intersects(points, polygon)) > 0L

  # Put XY first so the same mask repeats over every other dimension.
  permutation <- c(axis_positions, setdiff(seq_along(dim(grid)), axis_positions))
  original <- grid[[1L]]
  values <- aperm(original, permutation)
  values[!rep_len(inside, length(values))] <- NA
  values <- aperm(values, order(permutation))
  # aperm() drops the units class that xql_dataset_to_stars() may attach.
  if (inherits(original, "units")) values <- units::as_units(values, units(original))
  grid[[1L]] <- values
  stars::st_set_dimensions(grid, xy = axes)
}
