test_that("longitude bounding boxes validate inputs", {
  expect_error(xql_filter_longitude_bbox(data.frame(), "x", "y", c(0, 1), c(10, 20), c(0, 7)),
               "lazy xql table")
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    f <- function(lonlim = c(0, 1), latlim = c(10, 20), domain = c(0, 7), lon = "x", lat = "y") {
      xql_filter_longitude_bbox(grid, lon, lat, lonlim, latlim, domain)
    }
    for (d in list(NULL, 1, c("0", "7"), c(0, Inf), c(7, 0), c(0, 0))) expect_error(f(domain = d), "`domain`")
    for (b in list(NULL, 1, c("6", "1"), c(0, NA), c(-1, 1), c(0, 8), c(8, 1))) expect_error(f(lonlim = b), "`lonlim`")
    expect_error(f(latlim = c(20, 10)), "`latlim`")
    expect_error(f(lon = "missing"), "`lon_col`")
    expect_error(f(lat = "x"), "`lon_col` and `lat_col` must name distinct columns")
    expect_error(f(lonlim = c(6, 1), lat = "missing"), "`lat_col`")
    expect_error(f(lonlim = c(6, 1), latlim = c(20, 10)), "`latlim`")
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

test_that("wrapped bounds stay inclusive without snapping on floating axes", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    grid <- dplyr::collapse(dplyr::mutate(grid, xf = x * 0.5))
    wrapped <- xql_filter_longitude_bbox(
      grid, "xf", "y", c(2.75, 0.75), c(10, 20), c(0, 3.5)
    )
    rows <- dplyr::collect(dplyr::arrange(wrapped, xf, y))
    expect_equal(as.numeric(rows$xf), c(0, 0, 0.5, 0.5, 3, 3, 3.5, 3.5))
    expect_equal(as.numeric(rows$y), rep(c(10, 20), 4L))
    expect_equal(nrow(unique(rows[c("xf", "y")])), nrow(rows))

    boundary <- xql_filter_longitude_bbox(
      grid, "xf", "y", c(2.5, 0.5), c(20, 20), c(0, 3.5)
    )
    expect_equal(
      as.numeric(dplyr::collect(dplyr::arrange(boundary, xf))$xf),
      c(0, 0.5, 2.5, 3, 3.5)
    )
  })
})

test_that("wrapped integer bounds beyond int32 render integer literals and prune reads", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    wrapped <- xql_filter_longitude_bbox(
      grid, "x", "y", 3e9 + c(5.5, 1.5), c(9.5, 30.5), 3e9 + c(0, 7)
    )
    sql <- as.character(dbplyr::sql_render(wrapped))
    expect_match(sql, '"x" >= 3000000006 OR "x" <= 3000000001', fixed = TRUE)
    expect_no_match(sql, "3e\\+09|300000000[0-9]\\.0")

    rows <- dplyr::collect(dplyr::arrange(wrapped, x, y))
    expect_equal(as.numeric(rows$x), 3e9 + rep(c(0, 1, 6, 7), each = 3L))
    expect_equal(nrow(unique(rows[c("x", "y")])), nrow(rows))

    counter$reset()
    dplyr::collect(dplyr::select(wrapped, value))
    expect_equal(sort(counter$blocks()), c(0L, 6L))
  }, x_offset = 3e9)
})

test_that("wrapped fractional domains handle empty-side and meeting snapped bounds", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    one_empty <- xql_filter_longitude_bbox(
      grid, "x", "y", c(7.2, 0.5), c(10, 30), c(-0.5, 7.5)
    )
    expect_equal(
      as.numeric(dplyr::collect(dplyr::arrange(one_empty, x, y))$x),
      c(0, 0, 0)
    )

    both_empty <- xql_filter_longitude_bbox(
      grid, "x", "y", c(7.2, -0.2), c(10, 30), c(-0.5, 7.5)
    )
    empty_rows <- dplyr::collect(both_empty)
    expect_equal(nrow(empty_rows), 0L)
    expect_true(all(c("x", "y", "value") %in% names(empty_rows)))

    sub <- dplyr::collapse(dplyr::filter(grid, x >= 1L, x <= 6L))
    sub_one <- xql_filter_longitude_bbox(
      sub, "x", "y", c(6.2, 1.5), c(10, 30), c(0.2, 6.8)
    )
    expect_equal(
      as.numeric(dplyr::collect(dplyr::arrange(sub_one, x, y))$x),
      c(1, 1, 1)
    )

    sub_empty <- xql_filter_longitude_bbox(
      sub, "x", "y", c(6.2, 0.8), c(10, 30), c(0.2, 6.8)
    )
    expect_equal(nrow(dplyr::collect(sub_empty)), 0L)

    meeting <- xql_filter_longitude_bbox(
      grid, "x", "y", c(2.8, 2.2), c(10, 30), c(0, 7)
    )
    meeting_rows <- dplyr::collect(meeting)
    expect_equal(nrow(meeting_rows), 24L)
    expect_equal(nrow(unique(meeting_rows[c("x", "y")])), 24L)
  })
})
