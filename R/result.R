setClass("xql_result", contains = "DBIResult",
         slots = c(conn = "xql_connection", state = "environment"))

setMethod("dbSendQuery", c("xql_connection", "character"),
          function(conn, statement, ...) {
  state <- new.env(parent = emptyenv())
  state$query <- xql_context_sql(conn, statement)
  state$buffer <- xql_arrow_buffer(state$query)
  new("xql_result", conn = conn, state = state)
})

setMethod("dbIsValid", "xql_result", function(dbObj, ...) {
  dbIsValid(dbObj@conn) && !is.null(dbObj@state$query)
})

setMethod("dbClearResult", "xql_result", function(res, ...) {
  if (!is.null(res@state$buffer)) {
    res@state$buffer$close()
  }
  res@state$buffer <- NULL
  res@state$query <- NULL
  TRUE
})

setMethod("dbHasCompleted", "xql_result", function(res, ...) {
  dbIsValid(res) && res@state$buffer$done()
})

setMethod("dbFetch", "xql_result", function(res, n = -1, ...) {
  if (!dbIsValid(res)) {
    stop("Result is closed.", call. = FALSE)
  }
  res@state$buffer$take(n)
})

xql_arrow_buffer <- function(query) {
  stream <- NULL
  close_stream <- function() {
    if (!is.null(stream)) {
      nanoarrow::nanoarrow_pointer_release(stream)
      stream <<- NULL
    }
  }
  pull <- function() {
    if (is.null(stream)) {
      stream <<- xql_arrow_stream(query, micros = TRUE)
    }
    xql_pull_batch(stream)
  }
  empty <- function() {
    xql_table_to_data_frame(query$schema()$empty_table())
  }
  xql_fetch_buffer(pull = pull, empty = empty, close = close_stream)
}

xql_pull_batch <- function(stream) {
  batch <- stream$get_next()
  if (is.null(batch)) {
    return(NULL)
  }
  nanoarrow::convert_array(batch)
}

xql_table_to_data_frame <- function(table) {
  stream <- xql_arrow_stream(table, micros = TRUE)
  on.exit(nanoarrow::nanoarrow_pointer_release(stream))
  rows <- as.data.frame(stream)
  rownames(rows) <- NULL
  rows
}
