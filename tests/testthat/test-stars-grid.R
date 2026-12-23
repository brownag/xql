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

test_that("CF metadata survives opening a NetCDF file and materializing stars", {
  skip_if_no_xql()
  skip_if_not_installed("stars")
  path <- tempfile(fileext = ".nc")
  on.exit(unlink(path))
  make <- reticulate::py_eval(r"(lambda wkt, path: (lambda xr, np, pd: xr.Dataset(
    {
      't2m': (('time', 'lat', 'lon'), np.arange(12.0).reshape(3, 2, 2),
              {'units': 'K', 'grid_mapping': 'crs'}),
      'crs': ((), 0, {'crs_wkt': wkt}),
    },
    coords={'time': pd.date_range('2020-01-01', periods=3),
            'lat': [10.0, 20.0], 'lon': [100.0, 110.0]},
  ).to_netcdf(path))(__import__('xarray'), __import__('numpy'), __import__('pandas')))",
    convert = FALSE
  )
  make(sf::st_crs(4326)$wkt, path)

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
  cube <- xql_open(conn, path, name = "cf") |>
    dplyr::filter(lon > 100) |>
    xql_as_stars()

  expect_true(sf::st_crs(cube) == sf::st_crs(4326))
  expect_s3_class(cube$t2m, "units")
  expect_identical(as.character(units(cube$t2m)), "K")
  time <- stars::st_get_dimension_values(cube, "time", center = TRUE)
  expect_s3_class(time, "POSIXct")
  expect_equal(format(time, tz = "UTC"), c("2020-01-01", "2020-01-02", "2020-01-03"))
  expect_identical(attr(stars::st_dimensions(cube), "raster")$dimensions, c("lon", "lat"))
})

test_that("cftime axes convert on standard calendars and reject others", {
  skip_if_no_xql()
  skip_if_not_installed("stars")
  make <- reticulate::py_eval(r"(lambda calendar: __import__('xarray').Dataset(
    {'v': (('time',), [1.0, 2.0])},
    coords={'time': __import__('xarray').date_range(
      '2000-01-01', periods=2, calendar=calendar, use_cftime=True)},
  ))", convert = FALSE)

  cube <- xql_dataset_to_stars(make("standard"))
  expect_equal(
    format(stars::st_get_dimension_values(cube, "time", center = TRUE), tz = "UTC"),
    c("2000-01-01", "2000-01-02")
  )
  expect_error(xql_dataset_to_stars(make("noleap")), "`noleap` calendar")
})

test_that("review edge cases: argument-like names, bad CRS, fractional cftime, duplicate axes", {
  skip_if_no_xql()
  skip_if_not_installed("stars")
  xr <- reticulate::import("xarray", convert = FALSE)

  named <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'v': (('cell_midpoints', 'point'), [[1.0, 2.0], [3.0, 4.0]])},
    coords={'cell_midpoints': [1.0, 2.0], 'point': [5.0, 6.0]},
  ))", convert = FALSE)
  cube <- xql_dataset_to_stars(named)
  expect_identical(names(stars::st_dimensions(cube)), c("cell_midpoints", "point"))

  bad_crs <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'v': (('y', 'x'), [[1.0, 2.0]], {'crs_wkt': 'not a crs'})},
    coords={'y': [1.0], 'x': [1.0, 2.0]},
  ))", convert = FALSE)
  expect_true(is.na(sf::st_crs(xql_dataset_to_stars(bad_crs))))

  fractional <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'v': (('time',), [1.0, 2.0])},
    coords={'time': [__import__('cftime').DatetimeGregorian(2000, 1, 1, 0, 0, 0, 100000),
                     __import__('cftime').DatetimeGregorian(2000, 1, 1, 0, 0, 0, 200000)]},
  ))", convert = FALSE)
  time <- stars::st_get_dimension_values(xql_dataset_to_stars(fractional), "time", center = TRUE)
  expect_equal(as.numeric(time) - as.numeric(as.POSIXct("2000-01-01", tz = "UTC")), c(0.1, 0.2), tolerance = 1e-5)

  duplicate <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'v': (('y', 'x'), [[1.0, 2.0]])},
    coords={'y': ('y', [1.0], {'axis': 'X'}), 'x': [1.0, 2.0]},
  ))", convert = FALSE)
  expect_error(xql_dataset_to_stars(duplicate), "numeric rectilinear grid")
})

test_that("a dimensioned grid_mapping variable is kept", {
  skip_if_no_xql()
  dataset <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'v': (('i',), [1.0, 2.0], {'grid_mapping': 'crs'}), 'crs': (('i',), [7.0, 8.0])},
    coords={'i': [1, 2]},
  ))", convert = FALSE)
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  xql_register(conn, "dimmed", dataset)
  result <- dplyr::collect(dplyr::arrange(dplyr::tbl(conn, "dimmed"), i))
  expect_equal(result$crs, c(7, 8))
})

test_that("standard-calendar cftime axes keep Julian dates before 1582", {
  skip_if_no_xql()
  skip_if_not_installed("stars")
  make <- reticulate::py_eval(r"(lambda dates: __import__('xarray').Dataset(
    {'v': (('time',), [float(i) for i in range(len(dates))])},
    coords={'time': [__import__('cftime').DatetimeGregorian(*d) for d in dates]},
  ))", convert = FALSE)
  day <- 86400

  # Julian 1582-10-04 is followed directly by Gregorian 1582-10-15.
  changeover <- make(list(c(1582L, 10L, 4L), c(1582L, 10L, 15L)))
  time <- stars::st_get_dimension_values(xql_dataset_to_stars(changeover), "time", center = TRUE)
  expect_equal(diff(as.numeric(time)), day)

  # 1500 is a Julian leap year, so 02-29 exists and is one day after 02-28.
  leap <- make(list(c(1500L, 2L, 28L), c(1500L, 2L, 29L), c(1500L, 3L, 1L)))
  time <- stars::st_get_dimension_values(xql_dataset_to_stars(leap), "time", center = TRUE)
  expect_false(anyNA(time))
  expect_equal(diff(as.numeric(time)), c(day, day))
})

test_that("the CRS survives raster axes not named x and y", {
  skip_if_no_xql()
  skip_if_not_installed("stars")
  grid <- stars::st_as_stars(matrix(as.numeric(1:4), 2))
  grid <- stars::st_set_dimensions(grid, names = c("easting", "northing"))
  sf::st_crs(grid) <- 32610
  dataset <- as_xql_dataset(grid)
  expect_identical(reticulate::py_to_r(dataset$py$easting$attrs$get("axis")), "X")
  expect_identical(reticulate::py_to_r(dataset$py$northing$attrs$get("axis")), "Y")
  # The CRS is a CF grid-mapping coordinate, not a global attribute.
  variable <- names(grid)[[1L]]
  expect_identical(reticulate::py_to_r(dataset$py[[variable]]$attrs$get("grid_mapping")), "spatial_ref")
  expect_true(nzchar(reticulate::py_to_r(dataset$py$spatial_ref$attrs$get("crs_wkt"))))
  expect_null(reticulate::py_to_r(dataset$py$attrs$get("crs_wkt")))
  back <- xql_dataset_to_stars(dataset$py)
  expect_true(sf::st_crs(back) == sf::st_crs(32610))
  # Registration folds the grid-mapping coordinate into the variable.
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  xql_register(conn, "eastnorth", dataset)
  expect_false("spatial_ref" %in% DBI::dbListFields(conn, "eastnorth"))
  registered <- xql_as_stars(dplyr::tbl(conn, "eastnorth"))
  expect_true(sf::st_crs(registered) == sf::st_crs(32610))
})

test_that("the grid-mapping name avoids existing variables and dimensions", {
  skip_if_no_xql()
  skip_if_not_installed("stars")
  grid <- stars::st_as_stars(matrix(as.numeric(1:4), 2))
  names(grid) <- "spatial_ref"
  grid$spatial_ref_1 <- grid$spatial_ref * 10
  sf::st_crs(grid) <- 32610
  dataset <- as_xql_dataset(grid)
  expect_identical(
    reticulate::py_to_r(dataset$py$spatial_ref$attrs$get("grid_mapping")), "spatial_ref_2"
  )
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  xql_register(conn, "named", dataset)
  rows <- DBI::dbGetQuery(conn, "SELECT * FROM named")
  expect_setequal(rows$spatial_ref, 1:4)
  expect_equal(rows$spatial_ref_1, rows$spatial_ref * 10)

  # A dimension can hold the name too.
  grid <- stars::st_set_dimensions(grid["spatial_ref_1"], names = c("spatial_ref", "y"))
  back <- xql_dataset_to_stars(as_xql_dataset(grid)$py)
  expect_identical(names(dim(back)), c("spatial_ref", "y"))
  expect_true(sf::st_crs(back) == sf::st_crs(32610))
})

test_that("stars grids round-trip units and CRS through as_xql_dataset()", {
  skip_if_no_xql()
  skip_if_not_installed("stars")
  dataset <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'t': (('y', 'x'), [[1.0, 2.0], [3.0, 4.0]], {'units': 'm s-1', 'crs_wkt': 'EPSG:32610'})},
    coords={'y': [10.0, 20.0], 'x': [100.0, 120.0]},
  ))", convert = FALSE)
  first <- xql_dataset_to_stars(dataset)

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  xql_register(conn, "roundtrip", as_xql_dataset(first))
  second <- xql_as_stars(dplyr::tbl(conn, "roundtrip"))

  expect_identical(units(second$t), units(first$t))
  expect_true(sf::st_crs(second) == sf::st_crs(32610))
  expect_equal(as.vector(units::drop_units(second$t)), as.vector(units::drop_units(first$t)))
  expect_equal(
    stars::st_get_dimension_values(second, "x", center = TRUE),
    stars::st_get_dimension_values(first, "x", center = TRUE)
  )
})

test_that("coordinate units survive SQL and reach non-spatial stars dimensions", {
  skip_if_no_xql()
  skip_if_not_installed("stars")
  dataset <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'clay': (('depth', 'lat', 'lon'), [[[1.0, 2.0]], [[3.0, 4.0]], [[5.0, 6.0]]],
              {'units': '%', 'crs_wkt': 'EPSG:4326'})},
    coords={'depth': ('depth', [0.0, 5.0, 30.0], {'units': 'cm'}),
            'lat': ('lat', [40.0], {'units': 'degrees_north'}),
            'lon': ('lon', [-120.0, -119.0], {'units': 'degrees_east'})},
  ))", convert = FALSE)
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  xql_register(conn, "soil", dataset)
  query <- dplyr::filter(dplyr::tbl(conn, "soil"), depth >= 5)

  # xql keeps coordinate units on every dimension.
  ds <- xql_query_to_dataset(query)
  expect_identical(reticulate::py_to_r(ds$depth$attrs$get("units")), "cm")
  expect_identical(reticulate::py_to_r(ds$lon$attrs$get("units")), "degrees_east")

  cube <- xql_as_stars(query)
  depth <- stars::st_get_dimension_values(cube, "depth", center = TRUE)
  expect_s3_class(depth, "units")
  expect_identical(units::deparse_unit(depth), "cm")
  expect_equal(as.numeric(depth), c(5, 30))
  # Irregular depths keep exact centers through the point-value correction.
  full <- xql_as_stars(dplyr::tbl(conn, "soil"))
  full_depth <- stars::st_get_dimension_values(full, "depth", center = TRUE)
  expect_equal(as.numeric(full_depth), c(0, 5, 30))
  expect_identical(units::deparse_unit(full_depth), "cm")
  # x/y take their units from the CRS.
  expect_true(sf::st_crs(cube) == sf::st_crs(4326))
  expect_false(inherits(stars::st_get_dimension_values(cube, "lon", center = TRUE), "units"))

  # The depth units round-trip through as_xql_dataset().
  back <- as_xql_dataset(cube)
  expect_identical(reticulate::py_to_r(back$py$depth$attrs$get("units")), "cm")
  again <- xql_dataset_to_stars(back$py)
  expect_identical(
    units::deparse_unit(stars::st_get_dimension_values(again, "depth", center = TRUE)),
    "cm"
  )
})
