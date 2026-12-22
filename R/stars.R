#' Materialize a lazy xql query as a stars grid
#'
#' Reconstructs a grid with xarray-sql and converts it to a `stars` object.
#' The query must produce one numeric variable on a rectilinear grid with
#' finite numeric or time dimension coordinates. Curvilinear grids are
#' unsupported. The conversion preserves axis order and cell centers and
#' carries this CF metadata:
#'
#' - `units` on the variable become [units][units::units] when parseable.
#' - `units` on dimension coordinates, such as depth in `cm`, become
#'   [units][units::units] dimension values when parseable, except on the x
#'   and y axes: `stars` keeps one reference system per dimension, so x and y
#'   take their units from the CRS. xql itself keeps coordinate `units` on
#'   every dimension.
#' - `datetime64` and standard-calendar `cftime` coordinates become `POSIXct`
#'   in UTC. Other `cftime` calendars are rejected.
#' - The CRS from the variable's `grid_mapping` (its `crs_wkt` or
#'   `spatial_ref`), or a `crs_wkt`/`spatial_ref` attribute on the variable or
#'   dataset, is set when the grid has x and y axes. Axes are found by the CF
#'   `axis` or `standard_name` attributes, or by the names `x`/`y`,
#'   `lon`/`lat`, or `longitude`/`latitude`. If the x and y searches find the
#'   same coordinate, the conversion fails.
#'
#' @param x A lazy xql table, such as a query built from [xql_open()].
#' @return A `stars` object.
#' @export
xql_as_stars <- function(x) {
  xql_query_to_stars(x)
}

xql_query_to_dataset <- function(x) {
  # Inherited chunking can fail during coordinate discovery on filtered grids.
  xql_query_dataframe(x)$to_dataset(chunks = NULL)
}

xql_query_to_stars <- function(x) {
  xql_dataset_to_stars(xql_query_to_dataset(x))
}

xql_dataset_to_stars <- function(ds) {
  if (!requireNamespace("stars", quietly = TRUE)) {
    stop("Package 'stars' is required.", call. = FALSE)
  }

  unsupported <- "Expected one numeric rectilinear grid with dimension coordinates."
  py <- reticulate::import_builtins(convert = FALSE)
  variables <- reticulate::py_to_r(py$list(ds$data_vars))
  if (length(variables) != 1L) {
    stop(unsupported, call. = FALSE)
  }
  variable <- variables[[1L]]
  grid <- ds[[variable]]
  axes <- as.character(reticulate::py_to_r(grid$dims))
  coordinate_names <- reticulate::py_to_r(py$list(ds$coords))
  if (length(axes) == 0L || !all(axes %in% coordinate_names)) {
    stop(unsupported, call. = FALSE)
  }

  for (name in coordinate_names) {
    coordinate <- ds$coords[[name]]
    if (reticulate::py_to_r(coordinate$ndim) > 1L) {
      stop(unsupported, call. = FALSE)
    }
  }
  coordinates <- lapply(axes, function(axis) {
    coordinate <- ds$coords[[axis]]
    if (!identical(as.character(reticulate::py_to_r(coordinate$dims)), axis)) {
      stop(unsupported, call. = FALSE)
    }
    values <- xql_axis_values(coordinate, py)
    if (is.null(values) || !length(values) || !all(is.finite(as.numeric(values)))) {
      stop(unsupported, call. = FALSE)
    }
    values
  })
  names(coordinates) <- axes

  values <- reticulate::py_to_r(grid$values)
  if (!is.numeric(values) || !identical(dim(values), unname(lengths(coordinates)))) {
    stop(unsupported, call. = FALSE)
  }

  raster_axes <- c(xql_find_axis(ds, axes, "X"), xql_find_axis(ds, axes, "Y"))
  if (anyNA(raster_axes)) {
    raster_axes <- rep(NA_character_, 2)
  } else if (raster_axes[[1L]] == raster_axes[[2L]]) {
    stop(unsupported, call. = FALSE)
  }
  # stars keeps one refsys per dimension, so x/y units come from the CRS; every
  # other numeric dimension, such as depth, carries its coordinate units.
  for (axis in setdiff(axes, raster_axes)) {
    if (!inherits(coordinates[[axis]], "POSIXct")) {
      unit <- reticulate::py_to_r(ds$coords[[axis]]$attrs$get("units"))
      coordinates[[axis]] <- xql_with_units(coordinates[[axis]], unit)
    }
  }
  # Placeholder names keep dimension names from binding to st_dimensions()
  # arguments such as `cell_midpoints` or `point`.
  placeholders <- paste0(".xql_dim", seq_along(axes))
  dimensions <- do.call(
    stars::st_dimensions,
    c(
      stats::setNames(unname(coordinates), placeholders),
      list(.raster = placeholders[match(raster_axes, axes)], cell_midpoints = TRUE)
    )
  )
  names(dimensions) <- axes
  raster <- attr(dimensions, "raster")
  raster$dimensions <- raster_axes
  attr(dimensions, "raster") <- raster
  grid <- stars::st_as_stars(stats::setNames(list(values), variable), dimensions = dimensions)
  # Interval midpoints can shift on irregular or unordered coordinates.
  for (i in seq_along(axes)) {
    axis <- axes[[i]]
    reported <- stars::st_get_dimension_values(grid, axis, center = TRUE)
    if (!isTRUE(all.equal(as.numeric(reported), as.numeric(coordinates[[i]])))) {
      grid <- stars::st_set_dimensions(grid, axis, values = coordinates[[i]], point = TRUE)
    }
  }

  attrs <- ds[[variable]]$attrs
  grid[[variable]] <- xql_with_units(grid[[variable]], reticulate::py_to_r(attrs$get("units")))
  crs <- xql_dataset_crs(ds, variable)
  if (!is.na(crs) && !anyNA(raster_axes)) {
    sf::st_crs(grid) <- crs
  }
  grid
}

# CF unit strings that udunits cannot parse leave the values unchanged.
xql_with_units <- function(values, unit) {
  if (!is.character(unit) || length(unit) != 1L) {
    return(values)
  }
  with_units <- tryCatch(
    units::set_units(values, unit, mode = "standard"),
    error = function(e) NULL
  )
  if (is.null(with_units)) values else with_units
}

xql_axis_values <- function(coordinate, py) {
  kind <- reticulate::py_to_r(coordinate$dtype$kind)
  if (identical(kind, "M")) {
    values <- reticulate::py_to_r(coordinate$values)
    attr(values, "tzone") <- "UTC"
    return(values)
  }
  if (identical(kind, "O")) {
    calendar <- tryCatch(
      reticulate::py_to_r(coordinate$dt$calendar),
      error = function(e) NULL
    )
    if (is.null(calendar)) {
      return(NULL)
    }
    if (!calendar %in% c("standard", "gregorian", "proleptic_gregorian")) {
      stop(sprintf(
        "Time axis uses the `%s` calendar; only standard calendars convert to POSIXct.",
        calendar
      ), call. = FALSE)
    }
    # Elapsed seconds in the source calendar keep Julian dates before the
    # 1582 changeover on the correct instant; POSIXct is proleptic Gregorian.
    cftime <- reticulate::import("cftime", convert = FALSE)
    seconds <- cftime$date2num(
      coordinate$values, "seconds since 1970-01-01", calendar = calendar
    )
    seconds <- as.numeric(reticulate::py_to_r(seconds))
    return(as.POSIXct(seconds, tz = "UTC", origin = "1970-01-01"))
  }
  values <- reticulate::py_to_r(coordinate$values)
  if (!is.numeric(values)) {
    return(NULL)
  }
  as.vector(values)
}

xql_find_axis <- function(ds, axes, which) {
  names <- if (which == "X") c("x", "lon", "longitude") else c("y", "lat", "latitude")
  standard <- if (which == "X") {
    c("projection_x_coordinate", "longitude", "grid_longitude")
  } else {
    c("projection_y_coordinate", "latitude", "grid_latitude")
  }
  for (axis in axes) {
    attrs <- ds$coords[[axis]]$attrs
    cf_axis <- reticulate::py_to_r(attrs$get("axis"))
    standard_name <- reticulate::py_to_r(attrs$get("standard_name"))
    if (identical(cf_axis, which) || isTRUE(standard_name %in% standard)) {
      return(axis)
    }
  }
  match <- axes[tolower(axes) %in% names]
  if (length(match)) match[[1L]] else NA_character_
}

# The CRS from a variable's attributes, its CF grid-mapping variable, or the
# dataset's attributes. An unparseable CRS string counts as no CRS.
xql_dataset_crs <- function(ds, variable) {
  wkt <- xql_crs_wkt(ds[[variable]]$attrs)
  mapping <- reticulate::py_to_r(ds[[variable]]$attrs$get("grid_mapping"))
  if (is.null(wkt) && is.character(mapping) && length(mapping) == 1L &&
      reticulate::py_to_r(ds$variables$`__contains__`(mapping))) {
    wkt <- xql_crs_wkt(ds[[mapping]]$attrs)
  }
  if (is.null(wkt)) wkt <- xql_crs_wkt(ds$attrs)
  if (is.null(wkt)) {
    return(sf::st_crs(NA))
  }
  tryCatch(sf::st_crs(wkt), error = function(e) sf::st_crs(NA))
}

# The CRS xql_dataset_to_stars() would give `ds`: only a single-variable grid
# whose x and y axes are both found carries one.
xql_grid_crs <- function(ds) {
  py <- reticulate::import_builtins(convert = FALSE)
  variables <- reticulate::py_to_r(py$list(ds$data_vars))
  if (length(variables) != 1L) {
    return(sf::st_crs(NA))
  }
  axes <- as.character(reticulate::py_to_r(ds[[variables[[1L]]]]$dims))
  raster_axes <- c(xql_find_axis(ds, axes, "X"), xql_find_axis(ds, axes, "Y"))
  if (anyNA(raster_axes) || raster_axes[[1L]] == raster_axes[[2L]]) {
    return(sf::st_crs(NA))
  }
  xql_dataset_crs(ds, variables[[1L]])
}

xql_crs_wkt <- function(attrs) {
  for (key in c("crs_wkt", "spatial_ref")) {
    wkt <- reticulate::py_to_r(attrs$get(key))
    if (is.character(wkt) && length(wkt) == 1L && nzchar(wkt)) {
      return(wkt)
    }
  }
  NULL
}

# CF grid_mapping variables are scalars that cannot be registered as tables, so
# copy their CRS onto the variables that reference them and drop them.
xql_fold_grid_mapping <- function(ds) {
  py <- reticulate::import_builtins(convert = FALSE)
  all_names <- reticulate::py_to_r(py$list(ds$variables))
  mappings <- list()
  for (variable in reticulate::py_to_r(py$list(ds$data_vars))) {
    mapping <- reticulate::py_to_r(ds[[variable]]$attrs$get("grid_mapping"))
    if (is.character(mapping) && length(mapping) == 1L && mapping %in% all_names &&
        reticulate::py_to_r(ds[[mapping]]$ndim) == 0L) {
      mappings[[variable]] <- mapping
    }
  }
  if (!length(mappings)) {
    return(ds)
  }
  ds <- ds$copy()
  for (variable in names(mappings)) {
    wkt <- xql_crs_wkt(ds[[mappings[[variable]]]]$attrs)
    if (!is.null(wkt)) {
      ds[[variable]]$attrs$update(reticulate::dict(crs_wkt = wkt))
    }
  }
  ds$drop_vars(unique(unlist(mappings)))
}
