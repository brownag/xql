setClass("xql_result", contains = "DBIResult",
         slots = c(conn = "xql_connection", state = "environment"))

setMethod("dbSendQuery", c("xql_connection", "character"),
          function(conn, statement, ...) {
  state <- new.env(parent = emptyenv())
  state$statement <- statement
  # The time representation is fixed when the query is sent. Check the option
  # first: sending can already run the statement.
  state$use_nanotime <- xql_timestamp_nanotime()
  state$query <- xql_context_sql(conn, statement)
  state$fetched <- 0
  state$interrupted <- FALSE
  state$buffer <- xql_arrow_buffer(state$query, state$use_nanotime)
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
  !res@state$interrupted && res@state$buffer$done()
})

setMethod("dbFetch", "xql_result", function(res, n = -1, ...) {
  xql_result_check(res)
  if (res@state$interrupted) {
    stop("The fetch was interrupted; send the query again.", call. = FALSE)
  }
  # An interrupt can land while rows are moving between the stream, the buffer,
  # and the caller, so do not let a later fetch complete without them.
  withCallingHandlers({
    rows <- res@state$buffer$take(n)
    # A warning handler can clear the result during the fetch.
    xql_result_check(res)
    res@state$fetched <- res@state$fetched + nrow(rows)
    if (res@state$buffer$done()) {
      xql_result_forget(res)
    }
    rows
  }, interrupt = function(e) res@state$interrupted <- TRUE)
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
  ptype <- xql_empty_data_frame(res@state$query$schema()$empty_table(), res@state$use_nanotime)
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

xql_arrow_buffer <- function(query, use_nanotime) {
  r <- NULL
  warned <- FALSE
  batch <- NULL
  failed <- NULL
  pull <- function() {
    if (!is.null(failed)) {
      stop(failed)
    }
    if (is.null(r)) {
      r <<- xql_r_stream(query, use_nanotime)
    }
    if (is.null(batch)) {
      # A stream cannot resume after a failure: it would skip rows or end early,
      # and the partial result would look complete. Every later pull fails too.
      batch <<- tryCatch(r$stream$get_next(), error = function(e) {
        failed <<- e
        stop(e)
      })
    }
    if (is.null(batch)) {
      return(NULL)
    }
    # Keep the batch until it converts, in case a conversion warning exits. A
    # handler for that warning can itself fetch and so convert this batch first.
    current <- batch
    rows <- r$convert(current)
    if (!identical(batch, current)) {
      return(rows[0L, , drop = FALSE])
    }
    batch <<- NULL
    rows
  }
  xql_fetch_buffer(
    pull = pull,
    empty = function() {
      xql_empty_data_frame(query$schema()$empty_table(), use_nanotime)
    },
    close = function() {
      batch <<- NULL
      if (!is.null(r)) {
        nanoarrow::nanoarrow_pointer_release(r$stream)
      }
    },
    # Warn once per result, even if the warning is turned into an error.
    check = function() {
      if (!warned && !is.null(r) && r$truncated()) {
        warned <<- TRUE
        warning("Sub-microsecond timestamp precision was truncated; set ",
                "`options(xql.timestamp = \"nanotime\")` to keep it.", call. = FALSE)
      }
    }
  )
}

# The columns an empty table has as a data frame.
xql_empty_data_frame <- function(table, use_nanotime) {
  r <- xql_r_stream(table, use_nanotime)
  on.exit(nanoarrow::nanoarrow_pointer_release(r$stream))
  r$convert(r$stream)
}
