#' Create an xarray Dataset from R objects
#'
#' Constructs an `xarray.Dataset` backed by Python `xarray` from R vectors,
#' matrices, or arrays without writing raw Python strings. Python is initialized
#' lazily when this function is called.
#'
#' @param ... Named data variables (atomic vectors, matrices, or arrays).
#' @param coords Optional named list of 1D coordinate vectors. When `dims` is
#'   `NULL`, dimension names are inferred from `names(coords)` when their count
#'   matches the array rank.
#' @param dims Optional dimension names: either a character vector applied to
#'   all variables, or a named list of character vectors keyed by variable name.
#'   When `NULL`, dimension names are inferred from `names(coords)` or named
#'   `dimnames()` on each variable.
#' @param attrs Optional named list of global dataset attributes.
#' @return An `xql_dataset` S3 object wrapping a Python `xarray.Dataset`.
#' @export
xql_dataset <- function(..., coords = NULL, dims = NULL, attrs = NULL) {
  build_xql_dataset(list(...), coords = coords, dims = dims, attrs = attrs)
}

build_xql_dataset <- function(vars, coords = NULL, dims = NULL, attrs = NULL) {
  if (!is.list(vars) || length(vars) == 0L) {
    stop("At least one named data variable must be provided.", call. = FALSE)
  }
  var_names <- names(vars)
  if (is.null(var_names) || any(!nzchar(var_names)) || anyNA(var_names)) {
    stop("All data variables in `...` must be named.", call. = FALSE)
  }
  if (anyDuplicated(var_names)) {
    stop("Data variable names must be unique.", call. = FALSE)
  }

  if (!is.null(coords)) {
    if (!is.list(coords) || is.null(names(coords)) || any(!nzchar(names(coords)))) {
      stop("`coords` must be a named list of 1D coordinate vectors.", call. = FALSE)
    }
  }
  if (!is.null(attrs)) {
    if (!is.list(attrs) || is.null(names(attrs)) || any(!nzchar(names(attrs)))) {
      stop("`attrs` must be a named list.", call. = FALSE)
    }
  }

  explicit_coords <- if (is.null(coords)) character() else names(coords)
  inferred_coords <- if (is.null(coords)) list() else coords
  data_vars_py <- list()

  for (nm in var_names) {
    val <- vars[[nm]]
    if (!is.atomic(val)) {
      stop(sprintf("Variable `%s` must be an atomic vector, matrix, or array.", nm),
           call. = FALSE)
    }
    shape <- dim(val)
    if (is.null(shape)) {
      shape <- length(val)
    }
    rank <- length(shape)

    var_dims <- resolve_var_dims(nm, val, rank, dims, coords)
    if (length(var_dims) != rank) {
      stop(sprintf(
        "Variable `%s` has rank %d, but %d dimension name(s) were supplied.",
        nm, rank, length(var_dims)
      ), call. = FALSE)
    }

    # Validate against provided coords and infer from dimnames if needed
    dn <- dimnames(val)
    for (i in seq_along(var_dims)) {
      d <- var_dims[[i]]
      if (d %in% names(inferred_coords)) {
        if (length(inferred_coords[[d]]) != shape[[i]]) {
          stop(sprintf(
            "Coordinate `%s` has length %d, but dimension %d of `%s` has size %d.",
            d, length(inferred_coords[[d]]), i, nm, shape[[i]]
          ), call. = FALSE)
        }
        if (!(d %in% explicit_coords) && !is.null(dn) && !is.null(dn[[i]]) &&
            !identical(inferred_coords[[d]], dn[[i]])) {
          stop(sprintf(
            "Inferred coordinate labels for dimension `%s` conflict across variables (at `%s`).",
            d, nm
          ), call. = FALSE)
        }
      } else if (!is.null(dn) && !is.null(dn[[i]])) {
        inferred_coords[[d]] <- dn[[i]]
      }
    }

    py_arr <- r_array_to_py(val)
    data_vars_py[[nm]] <- reticulate::tuple(
      reticulate::tuple(as.list(var_dims)),
      py_arr
    )
  }

  xr <- reticulate::import("xarray", convert = FALSE)
  py_data_vars <- r_list_to_py_dict(data_vars_py)
  py_coords <- if (length(inferred_coords) > 0L) {
    r_list_to_py_dict(lapply(inferred_coords, r_array_to_py))
  } else {
    NULL
  }
  py_attrs <- if (!is.null(attrs) && length(attrs) > 0L) {
    r_list_to_py_dict(attrs)
  } else {
    NULL
  }

  py_ds <- xr$Dataset(
    data_vars = py_data_vars,
    coords = py_coords,
    attrs = py_attrs
  )
  new_xql_dataset(py_ds)
}

resolve_var_dims <- function(nm, val, rank, dims, coords) {
  if (!is.null(dims)) {
    if (is.character(dims)) {
      return(dims)
    }
    if (is.list(dims) && nm %in% names(dims)) {
      return(as.character(dims[[nm]]))
    }
    stop(sprintf("`dims` must be a character vector or a named list containing `%s`.", nm),
         call. = FALSE)
  }

  dn <- dimnames(val)
  if (!is.null(dn) && !is.null(names(dn)) && all(nzchar(names(dn)))) {
    return(names(dn))
  }

  if (!is.null(coords) && length(coords) == rank) {
    return(names(coords))
  }

  stop(sprintf(
    "Cannot infer dimension names for `%s`; supply `dims` or named `coords` matching its rank (%d).",
    nm, rank
  ), call. = FALSE)
}

r_list_to_py_dict <- function(x) {
  if (length(x) == 0L) {
    return(reticulate::dict())
  }
  reticulate::py_dict(keys = names(x), values = unname(x))
}

r_array_to_py <- function(x) {
  if (is.integer(x) && anyNA(x)) {
    storage.mode(x) <- "double"
  }
  np <- reticulate::import("numpy", convert = FALSE)
  if (is.null(dim(x))) {
    py_val <- if (inherits(x, c("Date", "POSIXt"))) {
      reticulate::r_to_py(unname(if (inherits(x, "POSIXlt")) as.POSIXct(x) else x))
    } else {
      reticulate::r_to_py(as.vector(x))
    }
    np$atleast_1d(np$asarray(py_val))
  } else {
    reticulate::r_to_py(x)
  }
}

new_xql_dataset <- function(py_obj) {
  structure(list(py = py_obj), class = "xql_dataset")
}

#' @export
format.xql_dataset <- function(x, ...) {
  builtins <- reticulate::import_builtins(convert = TRUE)
  paste0("<xql_dataset>\n", builtins$repr(x$py))
}

#' @export
print.xql_dataset <- function(x, ...) {
  cat(format(x, ...), "\n", sep = "")
  invisible(x)
}

#' @exportS3Method reticulate::r_to_py
r_to_py.xql_dataset <- function(x, convert = FALSE) {
  x$py
}

#' Coerce an R or Python object to an `xql_dataset`
#'
#' S3 generic for converting R objects (`matrix`, `array`, `list`, `data.frame`,
#' `stars`) or existing Python `xarray.Dataset` objects into an `xql_dataset`.
#'
#' @param x Object to coerce.
#' @param ... Additional arguments passed to methods.
#' @return An `xql_dataset` object.
#' @export
as_xql_dataset <- function(x, ...) {
  UseMethod("as_xql_dataset")
}

#' @export
as_xql_dataset.xql_dataset <- function(x, ...) {
  x
}

#' @export
as_xql_dataset.python.builtin.object <- function(x, ...) {
  xr <- reticulate::import("xarray", convert = FALSE)
  builtins <- reticulate::import_builtins(convert = TRUE)
  if (builtins$isinstance(x, xr$Dataset)) {
    return(new_xql_dataset(x))
  }
  if (builtins$isinstance(x, xr$DataArray)) {
    return(new_xql_dataset(x$to_dataset()))
  }
  stop("Python object must be an `xarray.Dataset` or `xarray.DataArray`.", call. = FALSE)
}

#' @export
as_xql_dataset.matrix <- function(x, coords = NULL, dims = NULL, name = "value",
                                  attrs = NULL, ...) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) {
    stop("`name` must be a single nonempty string.", call. = FALSE)
  }
  build_xql_dataset(stats::setNames(list(x), name), coords = coords, dims = dims, attrs = attrs)
}

#' @export
as_xql_dataset.array <- function(x, coords = NULL, dims = NULL, name = "value",
                                 attrs = NULL, ...) {
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) {
    stop("`name` must be a single nonempty string.", call. = FALSE)
  }
  build_xql_dataset(stats::setNames(list(x), name), coords = coords, dims = dims, attrs = attrs)
}

#' @export
as_xql_dataset.list <- function(x, coords = NULL, dims = NULL, attrs = NULL, ...) {
  if (length(x) == 0L || is.null(names(x)) || any(!nzchar(names(x)))) {
    stop("`x` must be a nonempty named list of data variables.", call. = FALSE)
  }
  build_xql_dataset(x, coords = coords, dims = dims, attrs = attrs)
}

#' @export
as_xql_dataset.data.frame <- function(x, dims, attrs = NULL, ...) {
  if (missing(dims) || !is.character(dims) || length(dims) == 0L || anyNA(dims)) {
    stop("`dims` must be a nonempty character vector of column names.", call. = FALSE)
  }
  missing_dims <- setdiff(dims, names(x))
  if (length(missing_dims) > 0L) {
    stop(sprintf("Dimension column(s) not found in `x`: %s.",
                 paste(missing_dims, collapse = ", ")), call. = FALSE)
  }
  value_cols <- setdiff(names(x), dims)
  if (length(value_cols) == 0L) {
    stop("`x` must contain at least one non-dimension data variable column.", call. = FALSE)
  }

  coords <- stats::setNames(
    lapply(dims, function(d) sort(unique(x[[d]]))),
    dims
  )
  shape <- lengths(coords)

  idx_mat <- do.call(cbind, lapply(dims, function(d) match(x[[d]], coords[[d]])))
  if (anyDuplicated(idx_mat)) {
    stop("Duplicate coordinate combinations found in `x`.", call. = FALSE)
  }

  var_list <- stats::setNames(vector("list", length(value_cols)), value_cols)
  for (col in value_cols) {
    vals <- x[[col]]
    na_val <- vals[NA_integer_]
    arr <- array(rep(na_val, prod(shape)), dim = shape)
    arr[idx_mat] <- vals
    var_list[[col]] <- arr
  }

  build_xql_dataset(var_list, coords = coords, dims = dims, attrs = attrs)
}

xql_unit_label <- function(x) {
  if (inherits(x, "units")) units::deparse_unit(x) else NULL
}

xql_drop_units <- function(x) {
  if (inherits(x, "units")) units::drop_units(x) else x
}

#' @export
as_xql_dataset.stars <- function(x, ...) {
  if (!requireNamespace("stars", quietly = TRUE)) {
    stop("Package `stars` is required to coerce a `stars` object.", call. = FALSE)
  }
  dims <- names(stars::st_dimensions(x))
  coords <- stats::setNames(
    lapply(dims, function(d) stars::st_get_dimension_values(x, d)),
    dims
  )
  coord_units <- lapply(coords, xql_unit_label)
  coords <- lapply(coords, xql_drop_units)
  vars <- unclass(x)
  var_names <- names(vars)
  if (is.null(var_names) || any(!nzchar(var_names))) {
    var_names <- paste0("v", seq_along(vars))
    names(vars) <- var_names
  }
  # Carry units as CF attributes so xql_as_stars() restores them.
  var_units <- lapply(vars, xql_unit_label)
  vars <- lapply(vars, xql_drop_units)
  dataset <- build_xql_dataset(vars, coords = coords, dims = dims)
  # Store the CRS as a CF grid-mapping coordinate that every variable names.
  crs <- sf::st_crs(x)
  if (!is.na(crs)) {
    xr <- reticulate::import("xarray", convert = FALSE)
    mapping <- xr$DataArray(0L, attrs = reticulate::dict(crs_wkt = crs$wkt))
    # Use a suffixed name if a variable or dimension is already `spatial_ref`.
    mapping_name <- utils::tail(make.unique(c(dims, var_names, "spatial_ref"), sep = "_"), 1L)
    dataset <- new_xql_dataset(
      dataset$py$assign_coords(r_list_to_py_dict(stats::setNames(list(mapping), mapping_name)))
    )
    for (name in var_names) {
      dataset$py[[name]]$attrs$update(reticulate::dict(grid_mapping = mapping_name))
    }
  }
  # Mark the raster axes so the CRS still applies when they are not named x/y.
  raster <- attr(stars::st_dimensions(x), "raster")$dimensions
  for (i in seq_along(raster)) {
    if (!is.na(raster[[i]]) && raster[[i]] %in% dims) {
      dataset$py[[raster[[i]]]]$attrs$update(reticulate::dict(axis = c("X", "Y")[[i]]))
    }
  }
  for (unit_set in list(var_units, coord_units)) {
    for (name in names(unit_set)) {
      if (!is.null(unit_set[[name]])) {
        dataset$py[[name]]$attrs$update(reticulate::dict(units = unit_set[[name]]))
      }
    }
  }
  dataset
}
