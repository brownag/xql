test_that("xql_dataset validates inputs without starting Python", {
  expect_error(xql_dataset(), "At least one named data variable")
  expect_error(xql_dataset(1:3), "must be named")
  expect_error(
    xql_dataset(v = 1:3, v = 4:6, coords = list(x = 1:3)),
    "must be unique"
  )
  expect_error(
    xql_dataset(v = matrix(1:6, nrow = 2), coords = list(y = 1:3, x = 1:3)),
    "Coordinate `y` has length 3, but dimension 1 of `v` has size 2"
  )
  expect_error(
    xql_dataset(v = matrix(1:6, nrow = 2)),
    "Cannot infer dimension names"
  )
})

test_that("xql_dataset creates an xarray Dataset and registers with xql", {
  skip_if_no_xql()

  ds <- xql_dataset(
    v = matrix(c(11L, 12L, 13L, 21L, 22L, 23L), nrow = 2, byrow = TRUE),
    coords = list(y = c(10L, 20L), x = c(100L, 120L, 140L)),
    attrs = list(title = "grid")
  )

  expect_s3_class(ds, "xql_dataset")
  expect_match(format(ds), "^<xql_dataset>\n")
  expect_true(inherits(reticulate::r_to_py(ds), "python.builtin.object"))

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  xql_register(conn, "grid", ds)
  res <- DBI::dbGetQuery(conn, "SELECT y, x, v FROM grid WHERE x >= 120 ORDER BY y, x")
  expect_equal(res$y, c(10L, 10L, 20L, 20L))
  expect_equal(res$x, c(120L, 140L, 120L, 140L))
  expect_equal(res$v, c(12L, 13L, 22L, 23L))
})

test_that("xql_dataset infers dims and coords from dimnames", {
  skip_if_no_xql()

  m <- matrix(c(1, 2, 3, 4), nrow = 2,
              dimnames = list(y = c("a", "b"), x = c("c", "d")))
  ds <- xql_dataset(v = m)

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  xql_register(conn, "named_grid", ds)
  res <- DBI::dbGetQuery(conn, "SELECT y, x, v FROM named_grid ORDER BY y, x")
  expect_equal(res$y, c("a", "a", "b", "b"))
  expect_equal(res$x, c("c", "d", "c", "d"))
  expect_equal(res$v, c(1, 3, 2, 4))

  # Length-1 coordinate must remain a 1D array, not a scalar
  ds1 <- xql_dataset(
    t = matrix(1:4, nrow = 1),
    coords = list(lat = 0L, lon = c(0L, 5L, 180L, 355L))
  )
  xql_register(conn, "single_lat", ds1)
  res1 <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM single_lat")
  expect_equal(as.integer(res1$n), 4L)
})

test_that("as_xql_dataset coerces data.frame, matrix, list, and python objects", {
  skip_if_no_xql()

  df <- data.frame(
    y = c(10L, 10L, 20L),
    x = c(100L, 120L, 100L),
    v = c(11L, 12L, 21L)
  )
  ds_df <- as_xql_dataset(df, dims = c("y", "x"))

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  xql_register(conn, "from_df", ds_df)
  res <- DBI::dbGetQuery(conn, "SELECT y, x, v FROM from_df ORDER BY y, x")
  expect_equal(res$v[1:3], c(11L, 12L, 21L))
  expect_true(is.na(res$v[4]))

  expect_error(
    as_xql_dataset(rbind(df, df[1, ]), dims = c("y", "x")),
    "Duplicate coordinate combinations"
  )

  # Coerce matrix and raw python Dataset
  m <- matrix(1:4, nrow = 2)
  ds_m <- as_xql_dataset(m, coords = list(y = 1:2, x = 1:2), name = "z")
  expect_s3_class(ds_m, "xql_dataset")
  expect_s3_class(as_xql_dataset(ds_m$py), "xql_dataset")

  # Register with chunks
  xql_register(conn, "chunked", ds_m, chunks = list(x = 1L))
  res_c <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM chunked")
  expect_equal(as.integer(res_c$n), 4L)
})

test_that("as_xql_dataset coerces stars objects", {
  skip_if_no_xql()
  skip_if_not_installed("stars")

  m <- matrix(c(11, 12, 21, 22), nrow = 2, byrow = TRUE)
  st <- stars::st_as_stars(list(v = m))
  ds <- as_xql_dataset(st)

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  xql_register(conn, "from_stars", st)
  res <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM from_stars")
  expect_equal(as.integer(res$n), 4L)
})

test_that("conflicting inferred dimnames error while explicit coords override", {
  m1 <- matrix(1:4, nrow = 2, dimnames = list(y = c("a", "b"), x = c("c", "d")))
  m2 <- matrix(5:8, nrow = 2, dimnames = list(y = c("a", "z"), x = c("c", "d")))
  expect_error(
    xql_dataset(v1 = m1, v2 = m2),
    "Inferred coordinate labels for dimension `y` conflict"
  )

  skip_if_no_xql()
  ds <- xql_dataset(v1 = m1, v2 = m2, coords = list(y = c("r1", "r2")))
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  xql_register(conn, "override_coords", ds)
  res <- DBI::dbGetQuery(
    conn,
    "SELECT y, x, v1, v2 FROM override_coords ORDER BY y, x"
  )
  expect_equal(res$y, c("r1", "r1", "r2", "r2"))
  expect_equal(res$x, c("c", "d", "c", "d"))
  expect_equal(res$v1, c(1L, 3L, 2L, 4L))
  expect_equal(res$v2, c(5L, 7L, 6L, 8L))
})

test_that("attrs and chunks preserve keys named convert or xr", {
  skip_if_no_xql()

  ds <- xql_dataset(
    v = matrix(1:4, nrow = 2),
    coords = list(y = 1:2, convert = 1:2),
    attrs = list(convert = TRUE, xr = "ok")
  )
  attrs_r <- reticulate::py_to_r(ds$py$attrs)
  expect_identical(attrs_r[["convert"]], TRUE)
  expect_identical(attrs_r[["xr"]], "ok")

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  xql_register(conn, "chunked_convert", ds, chunks = list(convert = 1L))
  res <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM chunked_convert")
  expect_equal(as.integer(res$n), 4L)
})

test_that("Date and POSIXt coordinates preserve temporal types", {
  skip_if_no_xql()

  dates <- as.Date(c("2024-01-01", "2024-01-02"))
  ds <- xql_dataset(
    v = c(10, 20),
    coords = list(date = dates)
  )
  ds1 <- xql_dataset(
    v = matrix(c(1, 2), nrow = 1),
    coords = list(date = dates[1], x = 1:2)
  )

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  xql_register(conn, "daily", ds)
  res <- DBI::dbGetQuery(conn, "SELECT date, v FROM daily ORDER BY date")
  expect_s3_class(res$date, "Date")
  expect_equal(res$date, dates)
  expect_equal(res$v, c(10, 20))

  xql_register(conn, "single_day", ds1)
  res1 <- DBI::dbGetQuery(conn, "SELECT date, x, v FROM single_day ORDER BY x")
  expect_s3_class(res1$date, "Date")
  expect_equal(res1$date, rep(dates[1], 2))
  expect_equal(res1$v, c(1, 2))

  times <- as.POSIXct(c("2024-01-01 00:00:00", "2024-01-01 12:00:00"), tz = "UTC")
  ds_t <- xql_dataset(v = c(1, 2), coords = list(time = times))
  xql_register(conn, "hourly", ds_t)
  res_t <- DBI::dbGetQuery(conn, "SELECT time, v FROM hourly ORDER BY time")
  expect_s3_class(res_t$time, "POSIXct")
  expect_equal(as.numeric(res_t$time), as.numeric(times))
})

test_that("sparse integer data frames map missing cells to SQL NULL while dense integers stay integer", {
  skip_if_no_xql()

  df_sparse <- data.frame(
    y = c(1L, 1L, 2L),
    x = c(1L, 2L, 1L),
    v = c(10L, 20L, 30L)
  )
  ds_sparse <- as_xql_dataset(df_sparse, dims = c("y", "x"))

  df_dense <- data.frame(
    y = c(1L, 1L, 2L, 2L),
    x = c(1L, 2L, 1L, 2L),
    v = c(10L, 20L, 30L, 40L)
  )
  ds_dense <- as_xql_dataset(df_dense, dims = c("y", "x"))
  expect_match(reticulate::py_to_r(reticulate::import_builtins(convert = TRUE)$str(ds_dense$py$data_vars[["v"]]$dtype)), "int")

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  xql_register(conn, "sparse_int", ds_sparse)
  counts <- DBI::dbGetQuery(
    conn,
    "SELECT COUNT(*) AS n_rows, COUNT(v) AS n_non_null, SUM(CASE WHEN v IS NULL THEN 1 ELSE 0 END) AS n_null FROM sparse_int"
  )
  expect_equal(as.integer(counts$n_rows), 4L)
  expect_equal(as.integer(counts$n_non_null), 3L)
  expect_equal(as.integer(counts$n_null), 1L)
})

test_that("as_xql_dataset handles variables named coords, dims, or attrs", {
  skip_if_no_xql()

  ds_list <- as_xql_dataset(list(coords = 1:2, dims = 3:4), dims = "x")
  ds_mat <- as_xql_dataset(matrix(1:4, nrow = 2), dims = c("y", "x"), name = "coords")
  ds_arr <- as_xql_dataset(array(1:4, dim = c(2, 2)), dims = c("y", "x"), name = "coords")

  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  xql_register(conn, "list_reserved", ds_list)
  res_list <- DBI::dbGetQuery(conn, "SELECT x, coords, dims FROM list_reserved ORDER BY x")
  expect_equal(res_list$coords, c(1L, 2L))
  expect_equal(res_list$dims, c(3L, 4L))

  xql_register(conn, "mat_reserved", ds_mat)
  res_mat <- DBI::dbGetQuery(conn, "SELECT coords FROM mat_reserved ORDER BY y, x")
  expect_equal(res_mat$coords, c(1L, 3L, 2L, 4L))

  xql_register(conn, "arr_reserved", ds_arr)
  res_arr <- DBI::dbGetQuery(conn, "SELECT coords FROM arr_reserved ORDER BY y, x")
  expect_equal(res_arr$coords, c(1L, 3L, 2L, 4L))
})
