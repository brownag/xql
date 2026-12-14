test_that("longitude bounding boxes validate inputs", {
  expect_error(xql_filter_longitude_bbox(data.frame(), "x", "y", c(0, 1), c(10, 20), c(0, 7)),
               "lazy xql table")
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    f <- function(lonlim = c(0, 1), latlim = c(10, 20), domain = c(0, 7), lon = "x", lat = "y") {
      xql_filter_longitude_bbox(grid, lon, lat, lonlim, latlim, domain)
    }
    for (d in list(1, c("0", "7"), c(0, Inf), c(7, 0), c(0, 0))) expect_error(f(domain = d), "`domain`")
    for (b in list(1, c(0, NA), c(-1, 1), c(0, 8), c(8, 1))) expect_error(f(lonlim = b), "`lonlim`")
    expect_error(f(latlim = c(20, 10)), "`ylim`")
    expect_error(f(lon = "missing"), "`x_col`")
    expect_error(f(lat = "x"), "distinct")
    expect_error(f(lonlim = c(6, 1), lat = "missing"), "`y_col`")
    expect_error(f(lonlim = c(6, 1), latlim = c(20, 10)), "`ylim`")
  })
})

test_that("ordinary and wrapped fractional bounds select exact unique cells", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    original_sql <- as.character(dbplyr::sql_render(grid))
    rows <- function(q) {
      r <- dplyr::collect(dplyr::arrange(q, x, y))
      list(x = as.numeric(r$x), y = as.numeric(r$y), value = r$value)
    }
    # value = 3 * x + (index of y)
    expected <- function(xs, ys) {
      g <- expand.grid(y = ys, x = xs)
      g <- g[order(g$x, g$y), ]
      list(x = as.numeric(g$x), y = as.numeric(g$y),
           value = 3 * g$x + match(g$y, c(10, 20, 30)) - 1)
    }

    ordinary <- xql_filter_longitude_bbox(grid, "x", "y", c(1.5, 3.5), c(15, 35), c(0, 7))
    expect_equal(rows(ordinary), expected(2:3, c(20, 30)))

    wrapped <- xql_filter_longitude_bbox(grid, "x", "y", c(5.5, 1.5), c(15, 35), c(0, 7))
    expect_s3_class(wrapped, "tbl_xql_connection")
    expect_identical(as.character(dbplyr::sql_render(grid)), original_sql)
    expect_equal(rows(wrapped), expected(c(0, 1, 6, 7), c(20, 30)))
    collected <- dplyr::collect(wrapped)
    expect_equal(nrow(collected), 8L)
    expect_equal(nrow(unique(collected[c("x", "y")])), nrow(collected))

    # Inclusive endpoints, including the domain ends.
    edges <- xql_filter_longitude_bbox(grid, "x", "y", c(7, 0), c(10, 30), c(0, 7))
    expect_equal(rows(edges), expected(c(0, 7), c(10, 20, 30)))
    point <- xql_filter_longitude_bbox(grid, "x", "y", c(7, 7), c(10, 10), c(0, 7))
    expect_equal(rows(point), expected(7, 10))
    whole <- xql_filter_longitude_bbox(grid, "x", "y", c(0, 7), c(10, 30), c(0, 7))
    expect_equal(nrow(dplyr::collect(whole)), 24L)
    adjacent <- xql_filter_longitude_bbox(grid, "x", "y", c(3, 2), c(10, 30), c(0, 7))
    expect_equal(nrow(dplyr::collect(adjacent)), 24L)
  })
})

test_that("wrapped bounds read only the chunks at both seam edges", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    blocks <- function(q) {
      counter$reset()
      dplyr::collect(dplyr::select(q, value))
      sort(counter$blocks())
    }
    expect_equal(blocks(grid), c(0L, 2L, 4L, 6L))
    wrapped <- xql_filter_longitude_bbox(grid, "x", "y", c(5.5, 1.5), c(9.5, 30.5), c(0, 7))
    expect_equal(blocks(wrapped), c(0L, 6L))
  })
})
