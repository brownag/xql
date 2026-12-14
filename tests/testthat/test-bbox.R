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
