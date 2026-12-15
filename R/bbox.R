#' Filter a lazy xql query by a native-coordinate bounding box
#'
#' Selects cell centers on a rectilinear grid using inclusive comparisons.
#' Bounds must use the grid's native coordinate system. Reversed bounds,
#' including bounds that wrap across a coordinate seam, are unsupported.
#'
#' @param x A lazy xql table, such as a query built from [xql_open()].
#' @param x_col,y_col Distinct names of the numeric coordinate columns in `x`.
#' @param xlim,ylim Numeric vectors of length two giving the finite lower and
#'   upper bounds for each column. Equal bounds select a single coordinate.
#' @return A filtered lazy xql table.
#' @export
xql_filter_bbox <- function(x, x_col, y_col, xlim, ylim) {
  bbox_filter(x, x_col, y_col, xlim, ylim)
}

# Shared builder. With `domain`, an `xlim` whose lower bound exceeds its upper
# wraps and selects the union [xlim[1], domain[2]] and [domain[1], xlim[2]].
bbox_filter <- function(x, x_col, y_col, xlim, ylim, domain = NULL) {
  wrapped <- !is.null(domain) && xlim[[1L]] > xlim[[2L]]
  bbox_validate(x, x_col, y_col, xlim, ylim, wrapped)

  integer <- bbox_integer_axes(x, c(x_col, y_col))
  ylim <- bbox_sql_bounds(ylim, integer[[2L]])
  xcol <- dplyr::sym(x_col)
  ycol <- dplyr::sym(y_col)
  if (wrapped) {
    lo <- bbox_sql_bounds(c(xlim[[1L]], domain[[2L]]), integer[[1L]])
    hi <- bbox_sql_bounds(c(domain[[1L]], xlim[[2L]]), integer[[1L]])
    dplyr::filter(
      x,
      !!xcol >= !!lo[[1L]] | !!xcol <= !!hi[[2L]],
      !!ycol >= !!ylim[[1L]],
      !!ycol <= !!ylim[[2L]]
    )
  } else {
    xlim <- bbox_sql_bounds(xlim, integer[[1L]])
    dplyr::filter(
      x,
      !!xcol >= !!xlim[[1L]],
      !!xcol <= !!xlim[[2L]],
      !!ycol >= !!ylim[[1L]],
      !!ycol <= !!ylim[[2L]]
    )
  }
}

# Integer axes are identified from the Arrow schema of a zero-row query, so no
# source values are read.
bbox_integer_axes <- function(x, cols) {
  probe <- utils::head(dplyr::select(x, dplyr::all_of(cols)), 0L)
  stream <- xql_as_nanoarrow_array_stream(probe)
  on.exit(nanoarrow::nanoarrow_pointer_release(stream))
  schema <- nanoarrow::infer_nanoarrow_schema(stream)
  formats <- vapply(schema$children[cols], function(child) child$format, "")
  unname(formats %in% c("c", "C", "s", "S", "i", "I", "l", "L"))
}

bbox_sql_bounds <- function(bounds, integer = FALSE) {
  # Integer SQL literals let DataFusion compare integer coordinates without
  # casting the column, which can prevent source chunk pruning. Only integer
  # axes are snapped inward (ceiling lower, floor upper); an interval without
  # an integer yields contradictory bounds and so an empty result.
  # ponytail: integer-axis bounds beyond 2^53 are emitted unsnapped as doubles.
  if (integer) {
    bounds <- c(ceiling(bounds[[1L]]), floor(bounds[[2L]]))
  }
  whole <- bounds == trunc(bounds)
  literals <- as.list(bounds)
  if (integer) {
    exact <- whole & abs(bounds) <= 2^53
    literals[exact] <- lapply(bounds[exact], function(b) {
      dbplyr::sql(format(b, scientific = FALSE))
    })
  } else {
    small <- whole & abs(bounds) <= .Machine$integer.max
    literals[small] <- as.list(as.integer(bounds[small]))
  }
  literals
}

bbox_validate <- function(x, x_col, y_col, xlim, ylim, wrapped = FALSE) {
  if (!inherits(x, "tbl_xql_connection")) {
    stop("`x` must be a lazy xql table.", call. = FALSE)
  }
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop("Package 'dplyr' is required.", call. = FALSE)
  }

  columns <- dplyr::tbl_vars(x)
  for (arg in c("x_col", "y_col")) {
    column <- get(arg, inherits = FALSE)
    if (!is.character(column) || length(column) != 1L ||
        is.na(column) || !nzchar(column) || !column %in% columns) {
      stop("`", arg, "` must name a column in `x`.", call. = FALSE)
    }
  }
  if (x_col == y_col) {
    stop("`x_col` and `y_col` must name distinct columns.", call. = FALSE)
  }

  for (arg in c("xlim", "ylim")) {
    bounds <- get(arg, inherits = FALSE)
    if (!is.vector(bounds, mode = "numeric") || length(bounds) != 2L ||
        !all(is.finite(bounds)) ||
        (bounds[[1L]] > bounds[[2L]] && !(wrapped && arg == "xlim"))) {
      stop("`", arg, "` must contain finite numeric bounds in lower-to-upper order.",
           call. = FALSE)
    }
  }
  invisible()
}
