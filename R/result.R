setClass("xql_result", contains = "DBIResult",
         slots = c(conn = "xql_connection", state = "environment"))

setMethod("dbSendQuery", c("xql_connection", "character"),
          function(conn, statement, ...) {
  if (!dbIsValid(conn)) {
    stop("Connection is closed.", call. = FALSE)
  }
  state <- new.env(parent = emptyenv())
  state$query <- conn@state$context$sql(statement)
  state$done <- FALSE
  new("xql_result", conn = conn, state = state)
})

setMethod("dbIsValid", "xql_result", function(dbObj, ...) {
  dbIsValid(dbObj@conn) && !is.null(dbObj@state$query)
})

setMethod("dbClearResult", "xql_result", function(res, ...) {
  xql_close_stream(res@state)
  res@state$query <- NULL
  res@state$buffer <- NULL
  TRUE
})

setMethod("dbHasCompleted", "xql_result", function(res, ...) {
  state <- res@state
  dbIsValid(res) && isTRUE(state$done) && is.null(state$buffer)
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
  empty <- function() {
    xql_table_to_data_frame(state$query$schema()$empty_table())
  }
  if (n == 0) {
    return(if (is.null(state$buffer)) empty() else state$buffer[0L, , drop = FALSE])
  }

  limit <- if (n == -1) Inf else n
  # Collect batches and bind once, so draining stays linear in the row count.
  batches <- list(state$buffer)
  have <- NROW(state$buffer)
  while (!state$done && have < limit) {
    batch <- xql_pull_batch(state)
    batches[[length(batches) + 1L]] <- batch
    have <- have + NROW(batch)
  }
  rows <- do.call(rbind, batches)
  if (is.null(rows)) {
    return(empty())
  }
  count <- min(limit, nrow(rows))
  state$buffer <- if (count < nrow(rows)) {
    rows[-seq_len(count), , drop = FALSE]
  }
  rows <- rows[seq_len(count), , drop = FALSE]
  rownames(rows) <- NULL
  # Probe one batch ahead so completion is known right after the last row.
  while (!state$done && is.null(state$buffer)) {
    state$buffer <- xql_pull_batch(state)
  }
  rows
})

xql_pull_batch <- function(state) {
  if (is.null(state$stream)) {
    state$stream <- xql_arrow_stream(state$query)
  }
  batch <- state$stream$get_next()
  if (is.null(batch)) {
    xql_close_stream(state)
    state$done <- TRUE
    return(NULL)
  }
  rows <- nanoarrow::convert_array(batch)
  if (nrow(rows) > 0L) rows
}

xql_close_stream <- function(state) {
  if (!is.null(state$stream)) {
    nanoarrow::nanoarrow_pointer_release(state$stream)
    state$stream <- NULL
  }
}

xql_table_to_data_frame <- function(table) {
  stream <- xql_arrow_stream(table)
  on.exit(nanoarrow::nanoarrow_pointer_release(stream))
  rows <- as.data.frame(stream)
  rownames(rows) <- NULL
  rows
}
