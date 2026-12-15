test_that("bounding boxes validate query, columns, and bounds", {
  expect_error(xql_filter_bbox(data.frame(), "x", "y", c(0, 1), c(10, 20)),
               "lazy xql table")

  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    for (column in list(NULL, 1, NA_character_, "", c("x", "y"), "missing")) {
      expect_error(xql_filter_bbox(grid, column, "y", c(0, 1), c(10, 20)), "`x_col`")
    }
    expect_error(xql_filter_bbox(grid, "x", "missing", c(0, 1), c(10, 20)), "`y_col`")
    expect_error(xql_filter_bbox(grid, "x", "x", c(0, 1), c(10, 20)), "distinct")
    for (bounds in list(1, c("0", "1"), c(0, Inf), c(0, NA), c(170, -170),
                        matrix(c(0, 1)), as.Date(c("2020-01-01", "2020-01-02")))) {
      expect_error(xql_filter_bbox(grid, "x", "y", bounds, c(10, 20)), "`xlim`")
    }
    expect_error(xql_filter_bbox(grid, "x", "y", c(0, 1), c(20, 10)), "`ylim`")
    for (bounds in list(NULL, 1, c("6", "1"), c(0, NA))) {
      expect_error(bbox_filter(grid, "x", "y", bounds, c(10, 20), domain = c(0, 7)), "`xlim`")
    }
  })
})

test_that("bounding boxes render plain quoted comparisons without changing the query", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    grid <- dplyr::collapse(dplyr::rename(grid, `odd"name` = x))
    original_sql <- dbplyr::sql_render(grid)
    bounded <- xql_filter_bbox(grid, 'odd"name', "y", c(0L, 1L), c(10L, 20L))
    expect_s3_class(bounded, "tbl_xql_connection")
    expect_identical(dbplyr::sql_render(grid), original_sql)
    sql <- as.character(dbplyr::sql_render(bounded))
    for (predicate in c('"odd""name" >= 0', '"odd""name" <= 1', '"y" >= 10', '"y" <= 20')) {
      expect_match(sql, predicate, fixed = TRUE)
    }
  })
})

test_that("inclusive bounding boxes select exact cells and prune value reads", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    bounded <- xql_filter_bbox(grid, "x", "y", c(0, 1), c(10, 20))
    rows <- dplyr::collect(dplyr::arrange(bounded, x, y))
    expect_equal(as.numeric(rows$x), c(0, 0, 1, 1))
    expect_equal(as.numeric(rows$y), c(10, 20, 10, 20))
    expect_equal(rows$value, c(0, 1, 3, 4))

    point <- xql_filter_bbox(grid, "x", "y", c(1, 1), c(20, 20))
    expect_equal(dplyr::collect(point)$value, 4)

    counter$reset()
    dplyr::collect(dplyr::select(grid, value))
    full_reads <- counter$count()
    counter$reset()
    dplyr::collect(dplyr::select(bounded, value))
    bounded_reads <- counter$count()
    expect_equal(c(full = full_reads, bounded = bounded_reads), c(full = 4L, bounded = 1L))
  })
})

test_that("fractional bounds snap on integer axes and prune value reads", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    original_sql <- as.character(dbplyr::sql_render(grid))
    reads <- function(q) {
      counter$reset()
      dplyr::collect(dplyr::select(q, value))
      counter$count()
    }
    xy <- function(q) {
      r <- dplyr::collect(dplyr::arrange(q, x, y))
      list(x = as.numeric(r$x), y = as.numeric(r$y), value = r$value)
    }

    bounded <- xql_filter_bbox(grid, "x", "y", c(0.5, 3.5), c(9.5, 20.5))
    expect_s3_class(bounded, "tbl_xql_connection")
    expect_identical(as.character(dbplyr::sql_render(grid)), original_sql)
    expect_match(as.character(dbplyr::sql_render(bounded)), '"x" >= 1', fixed = TRUE)
    expect_equal(xy(bounded), list(
      x = rep(1:3, each = 2), y = rep(c(10, 20), 3),
      value = as.vector(t(matrix(0:23, 8, 3, byrow = TRUE)[2:4, 1:2]))
    ))
    expect_equal(reads(grid), 4L)
    expect_equal(reads(bounded), 2L)
    counter$reset()
    dplyr::collect(dplyr::select(bounded, value))
    expect_equal(sort(counter$blocks()), c(0L, 2L))

    expect_equal(reads(xql_filter_bbox(grid, "x", "y", c(0.5, 1.5), c(10, 30))), 1L)
    negative <- xql_filter_bbox(grid, "x", "y", c(-1.5, 0.5), c(9.5, 30.5))
    expect_equal(xy(negative)$x, c(0, 0, 0))
    expect_equal(reads(negative), 1L)

    empty <- xql_filter_bbox(grid, "x", "y", c(2.2, 2.8), c(10, 30))
    expect_s3_class(empty, "tbl_xql_connection")
    rows <- dplyr::collect(empty)
    expect_equal(nrow(rows), 0L)
    expect_true(all(c("x", "y", "value") %in% names(rows)))
  })
})

test_that("fractional bounds stay inclusive on floating axes", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    grid <- dplyr::collapse(dplyr::mutate(grid, xf = x * 0.5))
    bounded <- xql_filter_bbox(grid, "xf", "y", c(0.25, 1.25), c(10, 20))
    rows <- dplyr::collect(dplyr::arrange(bounded, xf, y))
    expect_equal(as.numeric(rows$xf), c(0.5, 0.5, 1, 1))
    mixed <- xql_filter_bbox(grid, "x", "xf", c(0.5, 3.5), c(0.25, 1.25))
    rows <- dplyr::collect(dplyr::arrange(mixed, x, y))
    expect_equal(unique(as.numeric(rows$x)), c(1, 2))
    expect_equal(unique(as.numeric(rows$xf)), c(0.5, 1))
  })
})

test_that("whole integer-axis bounds beyond int32 render as integer literals", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    sql <- function(xlim) {
      as.character(dbplyr::sql_render(
        xql_filter_bbox(grid, "x", "y", xlim, c(10, 30))
      ))
    }
    big <- sql(c(3e9 + 0.5, 3e9 + 3))
    expect_match(big, '"x" >= 3000000001', fixed = TRUE)
    expect_match(big, '"x" <= 3000000003', fixed = TRUE)
    expect_no_match(big, "3e+09|3000000001\\.0")
    expect_match(sql(c(1, 2^60)), "1152921504606846976.0", fixed = TRUE)
  }, x_offset = 3e9)
})

test_that("integer bounds beyond int32 still prune value reads", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    reads <- function(q) {
      counter$reset()
      dplyr::collect(dplyr::select(q, value))
      counter$count()
    }
    bounded <- xql_filter_bbox(grid, "x", "y", 3e9 + c(2, 3), c(10, 30))
    expect_equal(
      as.numeric(dplyr::collect(dplyr::arrange(bounded, x, y))$x),
      3e9 + rep(2:3, each = 3)
    )
    expect_equal(reads(grid), 4L)
    expect_equal(reads(bounded), 1L)
  }, x_offset = 3e9)
})

test_that("wrapped fractional bounds on an integer axis snap on both sides", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    sql <- as.character(dbplyr::sql_render(
      xql_filter_longitude_bbox(grid, "x", "y", c(5.5, 1.5), c(10, 30), c(0, 7))
    ))
    expect_match(sql, '"x" >= 6 OR "x" <= 1', fixed = TRUE)
  })
})
