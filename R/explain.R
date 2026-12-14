#' Inspect the DataFusion plan for a lazy xql query
#'
#' Runs plain `EXPLAIN` to show how DataFusion plans the query without
#' executing its data scan. Compare the plans for filtered and unfiltered
#' queries alongside measured source reads when assessing pruning: the plan
#' itself does not measure reads.
#'
#' @param x A lazy xql table, such as a query built from [xql_open()].
#' @return A data frame of DataFusion plan rows.
#' @export
xql_explain <- function(x) {
  if (!inherits(x, "tbl_xql_connection")) {
    stop("`x` must be a lazy xql table.", call. = FALSE)
  }

  conn <- dbplyr::remote_con(x)
  sql <- as.character(dbplyr::sql_render(x))
  DBI::dbGetQuery(conn, paste("EXPLAIN", sql))
}
