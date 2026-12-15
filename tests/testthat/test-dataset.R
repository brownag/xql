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
