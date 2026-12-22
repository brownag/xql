test_that("polygon masks match bounded cell centers and prune source chunks", {
  skip_if_no_xql()
  skip_if_not_installed("sf")
  skip_if_not_installed("stars")

  with_pruning_fixture(function(grid, counter) {
    polygon <- sf::st_as_sfc(paste(
      "POLYGON ((0 10, 3 10, 3 25, 2 30, 0 30, 0 10),",
      "(1 15, 2.5 15, 2.5 24, 1 24, 1 15))"
    ), crs = 4326)
    s2 <- sf::sf_use_s2()
    counter$reset()
    masked <- xql_filter_spatial(grid, "x", "y", polygon)
    expect_equal(sort(unique(counter$blocks())), c(0L, 2L))
    expect_identical(sf::sf_use_s2(), s2)
    expect_equal(sf::st_crs(polygon)$epsg, 4326)

    expected <- stars::st_as_stars(
      list(value = array(c(0, 3, 6, 9, 1, 4, NA, 10, 2, 5, 8, NA), c(4L, 3L))),
      dimensions = stars::st_dimensions(x = 0:3, y = c(10, 20, 30),
                                        cell_midpoints = TRUE)
    )
    expect_s3_class(masked, "stars")
    expect_identical(names(dim(masked)), names(dim(expected)))
    x <- stars::st_get_dimension_values(masked, "x", center = TRUE)
    y <- stars::st_get_dimension_values(masked, "y", center = TRUE)
    expect_equal(sort(x), c(0, 1, 2, 3))
    expect_equal(sort(y), c(10, 20, 30))
    # SQL may discover coordinates in chunk order; align by cell center.
    expect_equal(masked[[1L]][order(x), order(y)], expected[[1L]])
  })
})

test_that("polygon masks preserve missing values and nonspatial dimensions", {
  skip_if_no_xql()
  skip_if_not_installed("sf")
  skip_if_not_installed("stars")

  dataset <- reticulate::py_eval(paste0(
    "__import__('xarray').Dataset(",
    "{'value': (('time', 'north', 'east'), ",
    "[[[1., float('nan')], [3., 4.]], [[5., 6.], [7., 8.]]])}, ",
    "coords={'time': [1, 2], 'north': [10, 20], 'east': [100, 110]})"
  ), convert = FALSE)
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  xql_register(conn, "spatial_grid", dataset)
  grid <- dplyr::tbl(conn, "spatial_grid")
  polygon <- sf::st_as_sfc("MULTIPOLYGON (((100 10, 110 10, 100 20, 100 10)))")

  masked <- xql_filter_spatial(grid, "east", "north", polygon)
  expect_identical(names(dim(masked)), c("time", "north", "east"))
  expect_equal(stars::st_get_dimension_values(masked, "time", center = TRUE), c(1, 2))
  expect_equal(stars::st_get_dimension_values(masked, "north", center = TRUE), c(10, 20))
  expect_equal(stars::st_get_dimension_values(masked, "east", center = TRUE), c(100, 110))
  expect_equal(masked[[1L]], array(c(1, 5, 3, 7, NA, 6, NA, NA), dim(masked)))
})

test_that("spatial filtering distinguishes empty bounds from a fully masked grid", {
  skip_if_no_xql()
  skip_if_not_installed("sf")
  skip_if_not_installed("stars")

  with_pruning_fixture(function(grid, counter) {
    outside <- sf::st_as_sfc("POLYGON ((20 10, 21 10, 20 30, 20 10))")
    expect_error(xql_filter_spatial(grid, "x", "y", outside), "no cell centers")
    missed <- sf::st_as_sfc("POLYGON ((0.2 11, 1.6 29, 0.2 15, 0.2 11))")
    masked <- xql_filter_spatial(grid, "x", "y", missed)
    expect_equal(dim(masked), c(x = 1L, y = 1L))
    expect_true(all(is.na(masked[[1L]])))
  })
})

test_that("spatial filtering rejects invalid geometries and unsupported grids", {
  expect_error(xql_filter_spatial(data.frame(), "x", "y", NULL), "lazy xql table")
  skip_if_no_xql()
  skip_if_not_installed("sf")
  skip_if_not_installed("stars")

  with_pruning_fixture(function(grid, counter) {
    for (wkt in c("POINT (0 10)", "POLYGON EMPTY",
                  "POLYGON ((0 10, 2 30, 0 30, 2 10, 0 10))",
                  "POLYGON Z ((0 10 1, 2 10 1, 0 30 1, 0 10 1))")) {
      expect_error(xql_filter_spatial(grid, "x", "y", sf::st_as_sfc(wkt)), "`polygon`")
    }
    infinite <- sf::st_polygon(list(rbind(c(0, 10), c(Inf, 10), c(0, 30), c(0, 10))))
    expect_error(xql_filter_spatial(grid, "x", "y", infinite), "`polygon`")
    polygon <- sf::st_as_sfc("POLYGON ((0 10, 2 10, 0 30, 0 10))")[[1L]]
    expect_error(xql_filter_spatial(grid, "value", "y", polygon), "grid dimensions")
    multiple <- dplyr::mutate(grid, other = value + 1)
    expect_error(xql_filter_spatial(multiple, "x", "y", polygon), "one numeric")
  })
})

test_that("polygon masks keep variable units and CRS", {
  skip_if_no_xql()
  skip_if_not_installed("sf")
  skip_if_not_installed("stars")
  dataset <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'v': (('y', 'x'), [[1.0, 2.0], [3.0, 4.0]], {'units': 'K', 'crs_wkt': 'EPSG:4326'})},
    coords={'y': [10.0, 20.0], 'x': [100.0, 120.0]},
  ))", convert = FALSE)
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  xql_register(conn, "units_grid", dataset)
  polygon <- sf::st_as_sfc("POLYGON ((90 5, 130 5, 90 25, 90 5))")

  masked <- xql_filter_spatial(dplyr::tbl(conn, "units_grid"), "x", "y", polygon)
  expect_s3_class(masked$v, "units")
  expect_identical(as.character(units(masked$v)), "K")
  expect_true(sf::st_crs(masked) == sf::st_crs(4326))
  expect_equal(sum(is.na(as.vector(masked$v))), 1L)
})

test_that("polygon masks reject a CRS that differs from the grid's", {
  skip_if_no_xql()
  skip_if_not_installed("sf")
  skip_if_not_installed("stars")
  dataset <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'v': (('y', 'x'), [[1.0, 2.0], [3.0, 4.0]], {'crs_wkt': 'EPSG:4326'})},
    coords={'y': [10.0, 20.0], 'x': [100.0, 120.0]},
  ))", convert = FALSE)
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  xql_register(conn, "crs_grid", dataset)
  grid <- dplyr::tbl(conn, "crs_grid")
  wkt <- "POLYGON ((90 5, 130 5, 90 25, 90 5))"

  # The mismatch is found from a zero-row query, before any cells are read.
  queries <- character()
  to_dataset <- xql_query_to_dataset
  local_mocked_bindings(xql_query_to_dataset = function(x) {
    queries <<- c(queries, xql_query_sql(x))
    to_dataset(x)
  })
  expect_error(
    xql_filter_spatial(grid, "x", "y", sf::st_as_sfc(wkt, crs = 3857)),
    "different CRSs"
  )
  expect_length(queries, 1L)
  expect_match(queries, "LIMIT 0")
  expect_s3_class(xql_filter_spatial(grid, "x", "y", sf::st_as_sfc(wkt, crs = 4326)), "stars")
  expect_s3_class(xql_filter_spatial(grid, "x", "y", sf::st_as_sfc(wkt)), "stars")
  # A grid whose x and y axes are not found carries no CRS, as in xql_as_stars().
  unnamed <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'v': (('b', 'a'), [[1.0, 2.0], [3.0, 4.0]], {'crs_wkt': 'EPSG:4326'})},
    coords={'b': [10.0, 20.0], 'a': [100.0, 120.0]},
  ))", convert = FALSE)
  xql_register(conn, "unnamed", unnamed)
  expect_s3_class(
    xql_filter_spatial(dplyr::tbl(conn, "unnamed"), "a", "b", sf::st_as_sfc(wkt, crs = 3857)),
    "stars"
  )
  # Equivalent CRSs written differently are accepted.
  expect_s3_class(
    xql_filter_spatial(grid, "x", "y", sf::st_as_sfc(wkt, crs = "OGC:CRS84")),
    "stars"
  )
})
