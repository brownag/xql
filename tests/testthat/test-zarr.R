test_that("a local Zarr store remains queryable after opening", {
  skip_if_no_xql()
  dir <- file.path(tempdir(), "xql-zarr-name")
  dir.create(dir, showWarnings = FALSE)
  path <- file.path(dir, "Xql.Zarr.abc.zarr")
  on.exit(unlink(dir, recursive = TRUE))
  dataset <- reticulate::py_eval(
    "__import__('xarray').Dataset({'v': ('i', [11, 7, 18])}, coords={'i': [3, 1, 2]})",
    convert = FALSE
  )
  dataset$to_zarr(path)

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
  expect_error(
    xql_open(conn, paste0(path, ".missing")),
    "existing local file or Zarr store"
  )
  expect_error(xql_open(conn, dir), "not a Zarr store")
  tbl <- xql_open(conn, path)
  expect_s3_class(tbl, "tbl_lazy")
  expect_s3_class(
    dplyr::tbl(conn, "xql_zarr_abc"),
    "tbl_lazy"
  )
  invisible(gc())

  result <- tbl |>
    dplyr::filter(v >= 10) |>
    dplyr::arrange(i) |>
    dplyr::collect()
  expect_equal(result$i, c(2, 3))
  expect_equal(result$v, c(18, 11))

  sql_result <- DBI::dbGetQuery(
    conn,
    "SELECT i, v FROM xql_zarr_abc WHERE v >= 10 ORDER BY i"
  )
  expect_equal(sql_result$i, c(2, 3))
  expect_equal(sql_result$v, c(18, 11))
})

test_that("native-coordinate filters skip Zarr source value chunks", {
  skip_if_no_xql()
  path <- tempfile(fileext = ".zarr")
  on.exit(unlink(path, recursive = TRUE))
  dataset <- reticulate::py_eval(
    r"(
__import__('xarray').Dataset(
    {'value': (('x', 'y'), __import__('numpy').arange(24.0).reshape(8, 3))},
    coords={'x': __import__('numpy').arange(8), 'y': [10, 20, 30]},
).chunk({'x': 2, 'y': 3})
)",
    convert = FALSE
  )
  dataset$to_zarr(path)

  fixture <- reticulate::py_run_string(
    r"(
def pruning_fixture():
    from xarray_sql import sql

    reads = []
    original = sql.read_xarray_table

    def count_value_read(block, names):
        if "value" in names:
            reads.append(block["x"].start)

    def tracking_reader(*args, **kwargs):
        return original(*args, _iteration_callback=count_value_read, **kwargs)

    def install():
        sql.read_xarray_table = tracking_reader

    def restore():
        sql.read_xarray_table = original

    return install, restore, reads.clear, lambda: len(reads), reads.copy

install, restore, reset, count, blocks = pruning_fixture()
)",
    local = TRUE, convert = FALSE
  )

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
  fixture$install()
  tryCatch({
    grid <- xql_open(conn, path, name = "zarr_pruning_grid")
    unfiltered <- dplyr::select(grid, value)
    filtered <- dplyr::select(dplyr::filter(grid, x < 2L), value)
    fixture$reset()
    dplyr::collect(unfiltered)
    unfiltered_reads <- reticulate::py_to_r(fixture$count())
    fixture$reset()
    rows <- dplyr::collect(filtered)
    filtered_reads <- reticulate::py_to_r(fixture$count())
  }, finally = fixture$restore())

  counts <- sprintf("unfiltered: %d; filtered: %d", unfiltered_reads, filtered_reads)
  expect_equal(sort(rows$value, na.last = TRUE), c(0, 1, 2, 3, 4, 5))
  if (unfiltered_reads <= 0L || filtered_reads <= 0L) {
    fail(paste("Value-chunk instrumentation recorded no reads for a scan;", counts))
  } else {
    expect_true(
      filtered_reads < unfiltered_reads,
      info = paste("No measured reduction in value-chunk reads;", counts)
    )
  }
})
