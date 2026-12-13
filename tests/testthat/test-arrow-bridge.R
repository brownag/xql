arrow_bridge_reader <- function() {
  reticulate::py_eval(
    r"(
(lambda pa: (lambda schema: pa.RecordBatchReader.from_batches(schema, [
    pa.RecordBatch.from_arrays([pa.array([1, None], type=pa.int32())], schema=schema),
    pa.RecordBatch.from_arrays([pa.array([3], type=pa.int32())], schema=schema),
]))(pa.schema([("v", pa.int32())])))(__import__("pyarrow"))
)",
    convert = FALSE
  )
}

test_that("the bridge preserves schema and batches after the producer is collected", {
  skip_if_no_xql()
  stream <- xql_arrow_stream(arrow_bridge_reader())
  invisible(gc())
  reticulate::py_eval("__import__('gc').collect()")

  schema <- stream$get_schema()
  expect_identical(format(schema), "<nanoarrow_schema struct<v: int32>>")
  expect_identical(as.data.frame(stream$get_next(schema))$v, c(1L, NA_integer_))
  expect_identical(as.data.frame(stream$get_next(schema))$v, 3L)
  expect_null(stream$get_next(schema))
  expect_null(stream$get_next(schema))
  stream$release()
  expect_false(nanoarrow::nanoarrow_pointer_is_valid(stream))
})

test_that("the Arrow reader takes ownership of the stream", {
  skip_if_no_xql()
  stream <- xql_arrow_stream(arrow_bridge_reader())
  reader <- arrow::RecordBatchReader$import_from_c(stream)
  expect_false(nanoarrow::nanoarrow_pointer_is_valid(stream))
  rm(stream)
  invisible(gc())

  table <- reader$read_table()
  expect_true(table$schema$Equals(arrow::schema(v = arrow::int32())))
  expect_identical(as.data.frame(table)$v, c(1L, NA_integer_, 3L))
})

test_that("both internal entry points convert a rendered lazy query", {
  skip_if_no_xql()
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  dataset <- reticulate::py_eval(
    "__import__('xarray').Dataset({'v': ('i', [11.0, 7.0, 18.0])}, coords={'i': [3, 1, 2]})",
    convert = FALSE
  )
  xql_register(conn, "observations", dataset)
  query <- dplyr::tbl(conn, "observations") |>
    dplyr::filter(v >= 10) |>
    dplyr::select(i, value = v) |>
    dplyr::arrange(i)

  stream <- xql_as_nanoarrow_array_stream(query)
  invisible(gc())
  expect_identical(
    format(stream$get_schema()),
    "<nanoarrow_schema struct<i: int64, value: double>>"
  )
  rows <- nanoarrow::convert_array_stream(stream)
  expect_equal(as.numeric(rows$i), c(2, 3))
  expect_identical(rows$value, c(18, 11))

  table <- xql_as_arrow_table(query)
  expect_true(table$schema$Equals(
    arrow::schema(i = arrow::int64(), value = arrow::float64())
  ))
  expect_equal(as.numeric(as.data.frame(table)$i), c(2, 3))
  expect_identical(as.data.frame(table)$value, c(18, 11))
})
