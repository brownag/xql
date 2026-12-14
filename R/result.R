setClass("xql_result", contains = "DBIResult",
         slots = c(conn = "xql_connection", state = "environment"))

setMethod("dbSendQuery", c("xql_connection", "character"),
          function(conn, statement, ...) {
  if (!dbIsValid(conn)) {
    stop("Connection is closed.", call. = FALSE)
  }
  state <- new.env(parent = emptyenv())
  state$query <- conn@state$context$sql(statement)
  state$offset <- 0L
  new("xql_result", conn = conn, state = state)
})

setMethod("dbIsValid", "xql_result", function(dbObj, ...) {
  dbIsValid(dbObj@conn) && !is.null(dbObj@state$query)
})

setMethod("dbClearResult", "xql_result", function(res, ...) {
  res@state$query <- NULL
  res@state$rows <- NULL
  TRUE
})

setMethod("dbHasCompleted", "xql_result", function(res, ...) {
  state <- res@state
  dbIsValid(res) && !is.null(state$rows) && state$offset == nrow(state$rows)
})

setMethod("dbFetch", "xql_result", function(res, n = -1, ...) {
  if (!dbIsValid(res)) {
    stop("Result is closed.", call. = FALSE)
  }
  if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < -1 ||
      n != trunc(n)) {
    stop("`n` must be a nonnegative whole number, -1, or Inf.", call. = FALSE)
  }

  state <- res@state
  if (n == 0) {
    if (!is.null(state$rows)) {
      return(state$rows[0L, , drop = FALSE])
    }
    table <- state$query$schema()$empty_table()
    return(xql_table_to_data_frame(table))
  }

  if (is.null(state$rows)) {
    state$rows <- xql_table_to_data_frame(state$query$to_arrow_table())
  }
  remaining <- nrow(state$rows) - state$offset
  count <- if (n == -1) remaining else min(n, remaining)
  rows <- state$rows[state$offset + seq_len(count), , drop = FALSE]
  state$offset <- state$offset + count
  rownames(rows) <- NULL
  rows
})

xql_table_to_data_frame <- function(table) {
  stream <- xql_arrow_stream(table)
  on.exit(nanoarrow::nanoarrow_pointer_release(stream))
  rows <- as.data.frame(stream)
  rownames(rows) <- NULL
  rows
}
