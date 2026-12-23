# Stream-agnostic row buffer with lazy pulling, offset slicing, and look-ahead
# completion probing.
#
# Rows leave the buffer only in the last step of take(), so an error or an
# escalated warning before that loses none. A pull that fails must fail again
# when repeated. `check()` runs once the rows for a fetch are pulled and before
# they are taken, and may warn.
xql_fetch_buffer <- function(pull, empty, close = function() NULL,
                             check = function() NULL) {
  done <- FALSE
  closed <- FALSE
  batches <- list()
  offset <- 0L
  available <- 0
  taken <- 0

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
    } else if (nrow(rows) > 0L) {
      batches[[length(batches) + 1L]] <<- rows
      available <<- available + nrow(rows)
    }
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
    # A warning handler can itself fetch and so take the rows pulled here. Start
    # over then, so that the rows returned are always checked and probed past.
    repeat {
      before <- taken
      while (!done && available < limit) {
        pull_batch()
      }
      check()
      # Probe past any empty batches for one more row, so completion is known
      # right after the last one. The next fetch meets a failure here again.
      tryCatch(
        while (!done && available <= limit) {
          pull_batch()
        },
        error = function(e) NULL
      )
      if (taken == before) break
    }
    if (available == 0) {
      return(empty())
    }

    # Slice only the returned rows; a partly read batch keeps an offset instead
    # of being copied.
    pieces <- list()
    left <- min(limit, available)
    end <- offset
    while (left > 0) {
      i <- length(pieces) + 1L
      start <- if (i == 1L) offset else 0L
      n_take <- min(left, nrow(batches[[i]]) - start)
      end <- start + n_take
      pieces[[i]] <- batches[[i]][start + seq_len(n_take), , drop = FALSE]
      left <- left - n_take
    }
    rows <- if (length(pieces) == 1L) pieces[[1L]] else xql_bind_rows(pieces)
    rownames(rows) <- NULL

    used_up <- end == nrow(batches[[length(pieces)]])
    batches <<- batches[seq_along(batches) > length(pieces) - !used_up]
    offset <<- if (used_up) 0L else end
    available <<- available - nrow(rows)
    taken <<- taken + 1
    rows
  }

  list(
    take = take,
    done = function() done && available == 0,
    close = function() {
      close_once()
      batches <<- list()
      offset <<- 0L
      available <<- 0
      done <<- TRUE
    }
  )
}

# rbind() for batches with the same columns, some of which may be data frames
# (Arrow structs), whose row names rbind() cannot combine.
xql_bind_rows <- function(pieces) {
  out <- lapply(seq_along(pieces[[1L]]), function(i) {
    parts <- lapply(pieces, function(piece) piece[[i]])
    if (is.data.frame(parts[[1L]])) xql_bind_rows(parts) else do.call(c, parts)
  })
  structure(out, names = names(pieces[[1L]]), class = "data.frame",
            row.names = .set_row_names(sum(vapply(pieces, nrow, 0L))))
}
