query_fixture <- function() {
  conn <- xql_connect()
  dataset <- reticulate::py_eval(
    "__import__('xarray').Dataset({'v': ('i', [2, 4, 6, 8])}, coords={'i': [0, 1, 2, 3]})",
    convert = FALSE
  )
  xql_register(conn, "toy table", dataset)
  conn
}

test_that("query execution rejects non-xql tables", {
  expect_error(xql_query_dataframe(data.frame(value = 1)), "must be a lazy xql table")
})

test_that("query execution rejects closed connections", {
  skip_if_no_xql()
  conn <- query_fixture()
  query <- dplyr::tbl(conn, "toy table")
  DBI::dbDisconnect(conn)
  expect_error(xql_query_dataframe(query), "Connection is closed")
  expect_error(xql_query_sql(query), "Connection is closed")
})

test_that("the returned DataFrame matches dbGetQuery on the rendered SQL", {
  skip_if_no_xql()
  conn <- query_fixture()
  on.exit(DBI::dbDisconnect(conn))
  query <- dplyr::arrange(dplyr::filter(dplyr::tbl(conn, "toy table"), v > 2), i)
  rows <- xql_table_to_data_frame(xql_query_dataframe(query)$to_arrow_table())
  expect_gt(nrow(rows), 0L)
  expect_equal(rows, DBI::dbGetQuery(conn, xql_query_sql(query)))
})
