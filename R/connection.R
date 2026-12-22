#' Connect to xarray-sql
#'
#' Creates a DataFusion context using `xarray_sql` in the Python environment
#' selected by reticulate. Python is initialized when this function is called.
#'
#' The connection supports read queries through DBI and dbplyr. `DBI::dbFetch()`
#' pulls incrementally from one Arrow stream, buffering batches as needed and
#' probing one batch ahead.
#'
#' @return An xarray-sql DBI connection. Close it with [DBI::dbDisconnect()].
#' @import DBI
#' @importFrom methods new setClass setMethod
#' @export
xql_connect <- function() {
  xql <- reticulate::import("xarray_sql", convert = FALSE)
  state <- new.env(parent = emptyenv())
  state$context <- xql$Context()
  state$results <- new.env(parent = emptyenv())
  state$next_result <- 0L
  new("xql_connection", state = state)
}

setClass("xql_connection", contains = "DBIConnection",
         slots = c(state = "environment"))

setMethod("dbIsValid", "xql_connection", function(dbObj, ...) {
  !is.null(dbObj@state$context)
})

setMethod("dbDisconnect", "xql_connection", function(conn, ...) {
  # Release the Arrow streams of results the caller left open.
  for (state in as.list(conn@state$results)) {
    xql_result_release(state)
  }
  conn@state$results <- new.env(parent = emptyenv())
  conn@state$context <- NULL
  TRUE
})

#' Register an xarray Dataset
#'
#' Registers an `xql_dataset`, a Python `xarray.Dataset`, or any R object
#' coercible via [as_xql_dataset()] with the connection's DataFusion context.
#' Datasets whose variables share the same dimensions are registered as a
#' single table. Otherwise, xarray-sql registers a schema containing one
#' table per dimension group.
#'
#' @param conn A connection from [xql_connect()].
#' @param name A single lowercase table or schema name without `.`.
#' @param dataset An `xql_dataset`, a Python `xarray.Dataset`, or an object
#'   coercible via [as_xql_dataset()].
#' @param chunks Optional named list or integer vector of chunk sizes per
#'   dimension (for example `list(x = 2L)`).
#' @return `conn`, invisibly.
#' @export
xql_register <- function(conn, name, dataset, chunks = NULL) {
  if (!dbIsValid(conn)) {
    stop("Connection is closed.", call. = FALSE)
  }
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) {
    stop("`name` must be a single nonempty string.", call. = FALSE)
  }
  # DataFusion resolves dots as catalog and schema separators.
  if (grepl(".", name, fixed = TRUE)) {
    stop("`name` must not contain `.`; choose a name without dots.", call. = FALSE)
  }
  # Registration folds names to lowercase, so quoted mixed-case lookups miss.
  if (name != tolower(name)) {
    stop("`name` must be lowercase; DataFusion folds registered names to lowercase.",
         call. = FALSE)
  }
  py_dataset <- if (inherits(dataset, "xql_dataset")) {
    dataset$py
  } else if (inherits(dataset, "python.builtin.object")) {
    dataset
  } else {
    as_xql_dataset(dataset)$py
  }
  py_dataset <- xql_fold_grid_mapping(py_dataset)
  if (is.null(chunks)) {
    conn@state$context$from_dataset(name, py_dataset)
  } else {
    if ((!is.list(chunks) && !is.numeric(chunks)) || is.null(names(chunks)) ||
        any(!nzchar(names(chunks)))) {
      stop("`chunks` must be a named list or integer vector.", call. = FALSE)
    }
    py_chunks <- r_list_to_py_dict(lapply(as.list(chunks), as.integer))
    conn@state$context$from_dataset(name, py_dataset, chunks = py_chunks)
  }
  invisible(conn)
}
