setClass("xql_result", contains = "DBIResult",
         slots = c(conn = "xql_connection", state = "environment"))

setMethod("dbSendQuery", c("xql_connection", "character"),
          function(conn, statement, ...) {
  state <- new.env(parent = emptyenv())
  state$query <- xql_context_sql(conn, statement)
  state$done <- FALSE
  # Pulled batches not yet returned; `offset` rows of the first are consumed.
  state$batches <- list()
  state$offset <- 0L
  new("xql_result", conn = conn, state = state)
})

setMethod("dbIsValid", "xql_result", function(dbObj, ...) {
  dbIsValid(dbObj@conn) && !is.null(dbObj@state$query)
})

setMethod("dbClearResult", "xql_result", function(res, ...) {
  xql_close_stream(res@state)
  res@state$query <- NULL
  res@state$batches <- list()
  TRUE
})

setMethod("dbHasCompleted", "xql_result", function(res, ...) {
  state <- res@state
  dbIsValid(res) && isTRUE(state$done) && length(state$batches) == 0L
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
    return(if (length(state$batches)) state$batches[[1L]][0L, , drop = FALSE] else empty())
  }

  limit <- if (n == -1) Inf else n
  # Each batch is stored as soon as it is pulled, so an error in a later pull
  # loses no rows.
  have <- sum(vapply(state$batches, nrow, 0L)) - state$offset
  if (!state$done && have < limit && !is.null(state$error)) {
    # Report a failed probe from the previous fetch once, before pulling again.
    error <- state$error
    state$error <- NULL
    stop(error)
  }
  while (!state$done && have < limit) {
    have <- have + xql_pull_batch(state)
  }
  if (length(state$batches) == 0L) {
    return(empty())
  }

  # Slice only the returned rows; a partly read batch keeps an offset instead
  # of being copied.
  pieces <- list()
  while (limit > 0 && length(state$batches)) {
    batch <- state$batches[[1L]]
    take <- min(limit, nrow(batch) - state$offset)
    pieces[[length(pieces) + 1L]] <-
      batch[state$offset + seq_len(take), , drop = FALSE]
    limit <- limit - take
    state$offset <- state$offset + take
    if (state$offset == nrow(batch)) {
      state$batches[[1L]] <- NULL
      state$offset <- 0L
    }
  }
  rows <- do.call(rbind, pieces)
  rownames(rows) <- NULL
  # Probe one batch ahead so completion is known right after the last row.
  # The rows above are already consumed, so a failed probe must not discard
  # them. The error is kept and raised by the next fetch that needs a pull.
  tryCatch(
    while (!state$done && length(state$batches) == 0L) {
      xql_pull_batch(state)
    },
    error = function(e) state$error <- e
  )
  rows
})

# Pulls one batch into `state$batches`; returns its row count.
xql_pull_batch <- function(state) {
  if (is.null(state$stream)) {
    state$stream <- xql_arrow_stream(state$query)
  }
  batch <- state$stream$get_next()
  if (is.null(batch)) {
    xql_close_stream(state)
    state$done <- TRUE
    return(0L)
  }
  rows <- nanoarrow::convert_array(batch)
  if (nrow(rows) > 0L) {
    state$batches[[length(state$batches) + 1L]] <- rows
  }
  nrow(rows)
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
