#' Open a local NetCDF file or Zarr store as a lazy table
#'
#' Opens a local NetCDF file or local Zarr directory with Python xarray and
#' registers it with the connection.
#' All data variables must share the same dimensions in the same order.
#' Keep the source available and the connection open while querying the table.
#'
#' @param conn A connection from [xql_connect()].
#' @param path Path to a local NetCDF file or local Zarr store directory.
#' @param name Table name; must not contain `.`. Defaults to the filename
#'   without its final extension, with each character outside `[A-Za-z0-9_]`
#'   replaced by `_`, then lowercased.
#' @return A lazy dbplyr table.
#' @export
xql_open <- function(conn, path, name = NULL) {
  if (!DBI::dbIsValid(conn)) {
    stop("Connection is closed.", call. = FALSE)
  }
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !nzchar(path) || !file.exists(path)) {
    stop("`path` must point to an existing local file or Zarr store.",
         call. = FALSE)
  }
  path <- normalizePath(path, mustWork = TRUE)
  if (is.null(name)) {
    name <- tolower(gsub("[^A-Za-z0-9_]", "_", tools::file_path_sans_ext(basename(path))))
  }
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) {
    stop("`name` must be a single nonempty string.", call. = FALSE)
  }
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("`xql_open()` requires the dplyr package.", call. = FALSE)
  }

  zarr_markers <- c(".zgroup", ".zarray", ".zmetadata", "zarr.json")
  if (dir.exists(path) && !any(file.exists(file.path(path, zarr_markers)))) {
    stop("`path` is a directory but not a Zarr store.", call. = FALSE)
  }

  xarray <- reticulate::import("xarray", convert = FALSE)
  dataset <- if (dir.exists(path)) {
    xarray$open_zarr(path)
  } else {
    xarray$open_dataset(path)
  }
  source <- dataset
  registered <- FALSE
  on.exit(if (!registered) source$close())
  dataset <- xql_fold_grid_mapping(dataset)

  df <- reticulate::import("xarray_sql.df", convert = FALSE)
  if (reticulate::py_len(df$group_vars_by_dims(dataset)) > 1L) {
    stop("Data variables must share the same dimensions in the same order.",
         call. = FALSE)
  }
  xql_register(conn, name, dataset)
  registered <- TRUE
  dplyr::tbl(conn, DBI::Id(table = name))
}
