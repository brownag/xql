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
  # Release the Arrow streams of results the caller left open. The connection
  # is closed and every result released even if one release fails.
  results <- as.list(conn@state$results)
  conn@state$results <- new.env(parent = emptyenv())
  conn@state$context <- NULL
  failures <- character()
  for (state in results) {
    tryCatch(xql_result_release(state), error = function(e) {
      failures <<- c(failures, conditionMessage(e))
    })
  }
  # Warn after the loop, so an escalated warning cannot skip a release.
  if (length(failures)) {
    warning("Could not release a result: ", paste(failures, collapse = "; "),
            call. = FALSE)
  }
  TRUE
})

setMethod("dbGetInfo", "xql_connection", function(dbObj, ...) {
  metadata <- reticulate::import("importlib.metadata", convert = TRUE)
  list(
    dbname = "xarray-sql",
    db.version = as.character(metadata$version("xarray-sql")),
    username = NA_character_,
    host = NA_character_,
    port = NA_character_
  )
})

# Schema and table names in the default catalog, without information_schema.
xql_tables <- function(conn) {
  if (!dbIsValid(conn)) {
    stop("Connection is closed.", call. = FALSE)
  }
  catalog <- conn@state$context$catalog()
  py <- reticulate::import_builtins(convert = FALSE)
  names_of <- function(x) as.character(unlist(reticulate::py_to_r(py$list(x$names()))))
  schemas <- setdiff(names_of(catalog), "information_schema")
  tables <- lapply(schemas, function(schema) names_of(catalog$schema(schema)))
  data.frame(
    schema = rep(schemas, lengths(tables)),
    table = as.character(unlist(tables)),
    stringsAsFactors = FALSE
  )
}

# Tables in the default schema are listed by name; tables in the per-dataset
# schemas created for multiple dimension groups are listed as `schema.table`.
setMethod("dbListTables", "xql_connection", function(conn, ...) {
  tables <- xql_tables(conn)
  public <- tables$schema == "public"
  sort(ifelse(public, tables$table, paste0(tables$schema, ".", tables$table)))
})

setMethod("dbExistsTable", c("xql_connection", "character"), function(conn, name, ...) {
  if (length(name) != 1L || is.na(name)) {
    stop("`name` must be a single string.", call. = FALSE)
  }
  name %in% dbListTables(conn)
})

setMethod("dbExistsTable", c("xql_connection", "Id"), function(conn, name, ...) {
  parts <- name@name
  if ("catalog" %in% names(parts) && !identical(parts[["catalog"]], "datafusion")) {
    stop("Only the default catalog `datafusion` is supported.", call. = FALSE)
  }
  schema <- if ("schema" %in% names(parts)) parts[["schema"]] else "public"
  tables <- xql_tables(conn)
  any(tables$schema == schema & tables$table == parts[["table"]])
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
