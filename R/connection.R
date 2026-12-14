#' Connect to xarray-sql
#'
#' Creates a DataFusion context using `xarray_sql` in the Python environment
#' selected by reticulate. Python is initialized when this function is called.
#'
#' The connection supports read queries through DBI and dbplyr. Query rows
#' are materialized in memory on the first fetch that requests rows.
#'
#' @return An xarray-sql DBI connection. Close it with [DBI::dbDisconnect()].
#' @import DBI
#' @importFrom methods new setClass setMethod
#' @export
xql_connect <- function() {
  xql <- reticulate::import("xarray_sql", convert = FALSE)
  state <- new.env(parent = emptyenv())
  state$context <- xql$Context()
  new("xql_connection", state = state)
}

setClass("xql_connection", contains = "DBIConnection",
         slots = c(state = "environment"))

setMethod("dbIsValid", "xql_connection", function(dbObj, ...) {
  !is.null(dbObj@state$context)
})

setMethod("dbDisconnect", "xql_connection", function(conn, ...) {
  conn@state$context <- NULL
  TRUE
})

#' Register an xarray Dataset
#'
#' Registers a Python Dataset with the connection's DataFusion context.
#' Datasets whose variables share the same dimensions are registered as a
#' single table. Otherwise, xarray-sql registers a schema containing one
#' table per dimension group.
#'
#' @param conn A connection from [xql_connect()].
#' @param name A single lowercase table or schema name without `.`.
#' @param dataset An existing Python `xarray.Dataset`.
#' @return `conn`, invisibly.
#' @export
xql_register <- function(conn, name, dataset) {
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
  conn@state$context$from_dataset(name, dataset)
  invisible(conn)
}
