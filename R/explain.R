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
  sql <- xql_query_sql(x)
  DBI::dbGetQuery(dbplyr::remote_con(x), paste("EXPLAIN", sql))
}
