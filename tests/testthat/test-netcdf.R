test_that("a local NetCDF file remains queryable after opening", {
  skip_if_no_xql()
  dir <- file.path(tempdir(), "xql-netcdf-name")
  dir.create(dir, showWarnings = FALSE)
  path <- file.path(dir, "Xql.NetCDF.abc.nc")
  on.exit(unlink(dir, recursive = TRUE))
  dataset <- reticulate::py_eval(
    "__import__('xarray').Dataset({'v': ('i', [11, 7, 18])}, coords={'i': [3, 1, 2]})",
    convert = FALSE
  )
  dataset$to_netcdf(path, engine = "netcdf4")

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
  expect_error(
    xql_open(conn, paste0(path, ".missing")),
    "existing local file or Zarr store"
  )
  expect_error(xql_open(conn, path, name = "a.b"), "without dots")
  tbl <- xql_open(conn, path)
  expect_s3_class(tbl, "tbl_lazy")
  expect_s3_class(
    dplyr::tbl(conn, "xql_netcdf_abc"),
    "tbl_lazy"
  )
  invisible(gc())

  result <- tbl |>
    dplyr::filter(v >= 10) |>
    dplyr::arrange(i) |>
    dplyr::collect()
  expect_equal(result$i, c(2, 3))
  expect_equal(result$v, c(18, 11))
})

test_that("opening NetCDF rejects data variables with different dimension tuples", {
  skip_if_no_xql()
  path <- tempfile(fileext = ".nc")
  on.exit(unlink(path))
  dataset <- reticulate::py_eval(
    r"(
__import__('xarray').Dataset({
    'v': (('i', 'j'), [[1, 2], [3, 4]]),
    'w': (('j', 'i'), [[5, 6], [7, 8]]),
})
)",
    convert = FALSE
  )
  dataset$to_netcdf(path, engine = "netcdf4")

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
  expect_error(xql_open(conn, path), "same dimensions in the same order")
})
