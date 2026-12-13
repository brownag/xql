test_that("a lazy query preserves grid axes, cell centers and values", {
  skip_if_no_xql()
  dataset <- reticulate::py_eval(
    r"(
__import__('xarray').Dataset(
    {'v': (('y', 'x'), [[11, 12, 13], [21, 22, 23]])},
    coords={'y': [10, 20], 'x': [100, 120, 140]},
)
)",
    convert = FALSE
  )
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  xql_register(conn, "grid", dataset)
  query <- dplyr::tbl(conn, "grid") |>
    dplyr::mutate(v = v + 1)

  cube <- xql_query_to_stars(query)
  expect_s3_class(cube, "stars")
  expect_named(cube, "v")
  expect_identical(names(stars::st_dimensions(cube)), c("y", "x"))
  expect_equal(dim(cube), c(y = 2L, x = 3L))
  expect_equal(stars::st_get_dimension_values(cube, "y"), c(10, 20))
  expect_equal(stars::st_get_dimension_values(cube, "x", where = "center"), c(100, 120, 140))
  expect_equal(stars::st_get_dimension_values(cube, "x", where = "start"), c(90, 110, 130))
  expect_equal(as.vector(cube$v), c(12, 22, 13, 23, 14, 24))
})

test_that("the grid converter rejects curvilinear coordinates", {
  skip_if_no_xql()
  dataset <- reticulate::py_eval(
    r"(
__import__('xarray').Dataset(
    {'v': (('i', 'j'), [[11, 12], [21, 22]])},
    coords={'i': [1, 2], 'j': [3, 4], 'lon': (('i', 'j'), [[1, 2], [2, 3]])},
)
)",
    convert = FALSE
  )
  expect_error(xql_dataset_to_stars(dataset), "numeric rectilinear grid")
})
