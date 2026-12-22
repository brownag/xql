setClass("xql_result", contains = "DBIResult",
         slots = c(conn = "xql_connection", state = "environment"))

setMethod("dbSendQuery", c("xql_connection", "character"),
          function(conn, statement, ...) {
  state <- new.env(parent = emptyenv())
  state$statement <- statement
  state$query <- xql_context_sql(conn, statement)
  state$fetched <- 0
  state$buffer <- xql_arrow_buffer(state$query)
  conn@state$next_result <- conn@state$next_result + 1L
  state$id <- as.character(conn@state$next_result)
  assign(state$id, state, envir = conn@state$results)
  new("xql_result", conn = conn, state = state)
})

# Detach first so a failed close is not retried by a later clear.
xql_result_release <- function(state) {
  buffer <- state$buffer
  state$buffer <- NULL
  state$query <- NULL
  if (!is.null(buffer)) {
    buffer$close()
  }
}

setMethod("dbIsValid", "xql_result", function(dbObj, ...) {
  dbIsValid(dbObj@conn) && !is.null(dbObj@state$query)
})

# The connection tracks results only while their streams may be open, so a
# dropped result can be collected once it has been read to the end.
xql_result_forget <- function(res) {
  results <- res@conn@state$results
  if (exists(res@state$id, envir = results, inherits = FALSE)) {
    rm(list = res@state$id, envir = results)
  }
}

setMethod("dbClearResult", "xql_result", function(res, ...) {
  xql_result_forget(res)
  xql_result_release(res@state)
  TRUE
})

xql_result_check <- function(res) {
  if (!dbIsValid(res)) {
    stop("Result is closed.", call. = FALSE)
  }
}

setMethod("dbHasCompleted", "xql_result", function(res, ...) {
  xql_result_check(res)
  res@state$buffer$done()
})

setMethod("dbFetch", "xql_result", function(res, n = -1, ...) {
  xql_result_check(res)
  rows <- res@state$buffer$take(n)
  res@state$fetched <- res@state$fetched + nrow(rows)
  if (res@state$buffer$done()) {
    xql_result_forget(res)
  }
  rows
})

setMethod("dbGetStatement", "xql_result", function(res, ...) {
  xql_result_check(res)
  res@state$statement
})

setMethod("dbGetRowCount", "xql_result", function(res, ...) {
  xql_result_check(res)
  res@state$fetched
})

setMethod("dbColumnInfo", "xql_result", function(res, ...) {
  xql_result_check(res)
  ptype <- xql_table_to_data_frame(res@state$query$schema()$empty_table())
  data.frame(
    name = names(ptype),
    type = vapply(ptype, function(col) class(col)[[1L]], ""),
    row.names = NULL
  )
})

setMethod("dbGetInfo", "xql_result", function(dbObj, ...) {
  xql_result_check(dbObj)
  list(
    statement = dbObj@state$statement,
    row.count = dbObj@state$fetched,
    rows.affected = 0L,
    has.completed = dbHasCompleted(dbObj)
  )
})

xql_arrow_buffer <- function(query) {
  stream <- NULL
  close_stream <- function() {
    if (!is.null(stream)) {
      nanoarrow::nanoarrow_pointer_release(stream)
      stream <<- NULL
    }
  }
  check <- NULL
  pull <- function() {
    if (is.null(stream)) {
      r <- xql_r_stream(query)
      stream <<- r$stream
      check <<- r$check
    }
    rows <- xql_pull_batch(stream)
    check()
    rows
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
  r <- xql_r_stream(table)
  on.exit(nanoarrow::nanoarrow_pointer_release(r$stream))
  rows <- as.data.frame(r$stream)
  r$check()
  rownames(rows) <- NULL
  rows
}
