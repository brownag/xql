# Stream-agnostic row buffer with lazy pulling, offset slicing, look-ahead
# completion probing, and deferred probe-error recovery.
xql_fetch_buffer <- function(pull, empty, close = function() NULL) {
  done <- FALSE
  closed <- FALSE
  batches <- list()
  offset <- 0L
  error <- NULL

  close_once <- function() {
    if (!closed) {
      closed <<- TRUE
      close()
    }
  }

  pull_batch <- function() {
    rows <- pull()
    if (is.null(rows)) {
      close_once()
      done <<- TRUE
      return(0L)
    }
    n_rows <- nrow(rows)
    if (n_rows > 0L) {
      batches[[length(batches) + 1L]] <<- rows
    }
    n_rows
  }

  take <- function(n = -1) {
    if (!is.numeric(n) || length(n) != 1L || is.na(n) || n < -1 ||
        n != trunc(n)) {
      stop("`n` must be a nonnegative whole number, -1, or Inf.", call. = FALSE)
    }
    if (n == 0) {
      return(if (length(batches)) batches[[1L]][0L, , drop = FALSE] else empty())
    }

    limit <- if (n == -1) Inf else n
    # Each batch is stored as soon as it is pulled, so an error in a later pull
    # loses no rows.
    have <- sum(vapply(batches, nrow, 0L)) - offset
    if (!done && have < limit && !is.null(error)) {
      # Report a failed probe from the previous fetch once, before pulling again.
      pending <- error
      error <<- NULL
      stop(pending)
    }
    while (!done && have < limit) {
      have <- have + pull_batch()
    }
    if (length(batches) == 0L) {
      return(empty())
    }

    # Slice only the returned rows; a partly read batch keeps an offset instead
    # of being copied.
    pieces <- list()
    while (limit > 0 && length(batches)) {
      batch <- batches[[1L]]
      n_take <- min(limit, nrow(batch) - offset)
      pieces[[length(pieces) + 1L]] <-
        batch[offset + seq_len(n_take), , drop = FALSE]
      limit <- limit - n_take
      offset <<- offset + n_take
      if (offset == nrow(batch)) {
        batches[[1L]] <<- NULL
        offset <<- 0L
      }
    }
    rows <- if (length(pieces) == 1L) pieces[[1L]] else do.call(rbind, pieces)
    rownames(rows) <- NULL
    # Probe ahead past any empty batches so completion is known right after the
    # last row. The rows above are already consumed, so a failed probe must not
    # discard them.
    tryCatch(
      while (!done && length(batches) == 0L) {
        pull_batch()
      },
      error = function(e) {
        error <<- e
      }
    )
    rows
  }

  # Put rows back in front, as if they had not been taken.
  unread <- function(rows) {
    if (nrow(rows) == 0L) {
      return(invisible())
    }
    if (offset > 0L) {
      batches[[1L]] <<- batches[[1L]][-seq_len(offset), , drop = FALSE]
      offset <<- 0L
    }
    batches <<- c(list(rows), batches)
    invisible()
  }

  list(
    take = take,
    unread = unread,
    done = function() isTRUE(done) && length(batches) == 0L,
    close = function() {
      close_once()
      batches <<- list()
      offset <<- 0L
      error <<- NULL
      done <<- TRUE
    }
  )
}
