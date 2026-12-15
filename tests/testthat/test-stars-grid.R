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

test_that("grid conversion preserves regular offset/delta and exact centers on irregular or unordered axes", {
  skip_if_no_xql()
  skip_if_not_installed("stars")

  irregular <- reticulate::py_eval(
    r"(
__import__('xarray').Dataset(
    {'v': (('y', 'x'), [[11, 12, 13, 14], [21, 22, 23, 24]])},
    coords={'y': [10, 20], 'x': [0, 1, 4, 10]},
)
)",
    convert = FALSE
  )
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  xql_register(conn, "irregular_grid", irregular)

  cube <- xql_as_stars(dplyr::tbl(conn, "irregular_grid"))
  dims <- stars::st_dimensions(cube)
  expect_false(dims$y$point)
  expect_equal(dims$y$offset, 5)
  expect_equal(dims$y$delta, 10)
  expect_true(dims$x$point)
  expect_equal(stars::st_get_dimension_values(cube, "y", where = "start"), c(5, 15))
  expect_equal(stars::st_get_dimension_values(cube, "x", center = TRUE), c(0, 1, 4, 10))
  expect_equal(as.vector(cube$v), c(11, 21, 12, 22, 13, 23, 14, 24))

  unordered <- reticulate::py_eval(
    r"(
__import__('xarray').Dataset(
    {'v': (('x', 'y'), [[20, 21], [30, 31], [0, 1], [10, 11]])},
    coords={'x': [2, 3, 0, 1], 'y': [10, 20]},
)
)",
    convert = FALSE
  )
  unordered_cube <- xql_dataset_to_stars(unordered)
  unordered_dims <- stars::st_dimensions(unordered_cube)
  expect_true(unordered_dims$x$point)
  expect_false(unordered_dims$y$point)
  expect_equal(unordered_dims$y$offset, 5)
  expect_equal(unordered_dims$y$delta, 10)
  expect_equal(stars::st_get_dimension_values(unordered_cube, "x", center = TRUE), c(2, 3, 0, 1))
  expect_equal(
    unordered_cube$v[order(stars::st_get_dimension_values(unordered_cube, "x", center = TRUE)), ],
    array(c(0, 10, 20, 30, 1, 11, 21, 31), c(x = 4L, y = 2L))
  )
})

test_that("filtered chunked queries materialize with exact centers", {
  skip_if_no_xql()
  skip_if_not_installed("stars")

  with_pruning_fixture(function(grid, counter) {
    counter$reset()
    cube <- xql_filter_bbox(grid, "x", "y", c(0, 3), c(10, 30)) |>
      xql_as_stars()
    expect_equal(sort(unique(counter$blocks())), c(0L, 2L))
    x <- stars::st_get_dimension_values(cube, "x", center = TRUE)
    y <- stars::st_get_dimension_values(cube, "y", center = TRUE)
    expect_equal(sort(x), c(0, 1, 2, 3))
    expect_equal(sort(y), c(10, 20, 30))
    expect_equal(
      cube$value[order(x), order(y)],
      array(c(0, 3, 6, 9, 1, 4, 7, 10, 2, 5, 8, 11), c(x = 4L, y = 3L))
    )
  })
})
