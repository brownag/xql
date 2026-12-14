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
        !all(is.finite(bounds)) || bounds[[1L]] > bounds[[2L]]) {
      stop("`", arg, "` must contain finite numeric bounds in lower-to-upper order.",
           call. = FALSE)
    }
  }

  xlim <- bbox_sql_bounds(xlim)
  ylim <- bbox_sql_bounds(ylim)
  dplyr::filter(
    x,
    !!dplyr::sym(x_col) >= !!xlim[[1L]],
    !!dplyr::sym(x_col) <= !!xlim[[2L]],
    !!dplyr::sym(y_col) >= !!ylim[[1L]],
    !!dplyr::sym(y_col) <= !!ylim[[2L]]
  )
}

bbox_sql_bounds <- function(bounds) {
  # Integral SQL literals let DataFusion compare integer coordinates without
  # casting the column, which can prevent source chunk pruning.
  whole <- bounds == trunc(bounds) & abs(bounds) <= .Machine$integer.max
  literals <- as.list(bounds)
  literals[whole] <- as.list(as.integer(bounds[whole]))
  literals
}
