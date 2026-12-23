skip_if_no_xql <- function() {
  if (!identical(Sys.getenv("XQL_RUN_PYTHON_TESTS"), "true")) {
    testthat::skip("Set XQL_RUN_PYTHON_TESTS=true to run Python integration tests")
  }

  reticulate::import("xarray_sql")
  invisible(NULL)
}

# Convert a PyArrow table as dbFetch() converts a query's rows.
fetch_table <- function(table) {
  xql_arrow_buffer(table, xql_timestamp_nanotime())$take()
}
