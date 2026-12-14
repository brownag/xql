# Single path for running a lazy xql table: validate, render, hand to DataFusion.
#
# remote_query() and sql_render() produced identical SQL on the translation and
# bbox query shapes (plain, renamed/collapsed, bbox-filtered, grouped); use
# remote_query(), the SQL dbplyr itself sends to the connection.
xql_query_sql <- function(x) {
  if (!inherits(x, "tbl_xql_connection")) {
    stop("`x` must be a lazy xql table.", call. = FALSE)
  }
  if (!DBI::dbIsValid(dbplyr::remote_con(x))) {
    stop("Connection is closed.", call. = FALSE)
  }
  as.character(dbplyr::remote_query(x))
}

xql_context_sql <- function(conn, sql) {
  if (!DBI::dbIsValid(conn)) {
    stop("Connection is closed.", call. = FALSE)
  }
  conn@state$context$sql(sql)
}

xql_query_dataframe <- function(x) {
  sql <- xql_query_sql(x)
  xql_context_sql(dbplyr::remote_con(x), sql)
}
