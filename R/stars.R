#' Materialize a lazy xql query as a stars grid
#'
#' Reconstructs a grid with xarray-sql and converts it to a `stars` object.
#' The query must produce one numeric variable on a rectilinear grid with
#' finite numeric dimension coordinates. Curvilinear grids are unsupported.
#' The conversion preserves axis order and cell centers and does not infer a
#' coordinate reference system or preserve general CF metadata.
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
    values <- reticulate::py_to_r(coordinate$values)
    if (!is.numeric(values) || !length(values) || !all(is.finite(values))) {
      stop(unsupported, call. = FALSE)
    }
    as.vector(values)
  })

  values <- reticulate::py_to_r(grid$values)
  if (!is.numeric(values) || !identical(dim(values), lengths(coordinates))) {
    stop(unsupported, call. = FALSE)
  }

  raster_axes <- if (all(c("x", "y") %in% axes)) c("x", "y") else rep(NA_character_, 2)
  dimensions <- do.call(
    stars::st_dimensions,
    c(coordinates, list(.raster = raster_axes, cell_midpoints = TRUE))
  )
  names(dimensions) <- axes
  grid <- stars::st_as_stars(stats::setNames(list(values), variable), dimensions = dimensions)
  # Interval midpoints can shift on irregular or unordered coordinates.
  for (i in seq_along(axes)) {
    axis <- axes[[i]]
    reported <- stars::st_get_dimension_values(grid, axis, center = TRUE)
    if (!isTRUE(all.equal(reported, coordinates[[i]]))) {
      grid <- stars::st_set_dimensions(grid, axis, values = coordinates[[i]], point = TRUE)
    }
  }
  grid
}
