test_that("xql_explain rejects unsupported input", {
  expect_error(xql_explain(data.frame(value = 1)), "must be a lazy xql table")
})

test_that("xql_explain returns plans without reading source values", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    queries <- list(
      dplyr::select(grid, value),
      dplyr::select(dplyr::filter(grid, x < 2L), value)
    )
    for (query in queries) {
      counter$reset()
      plan <- xql_explain(query)
      expect_equal(counter$count(), 0L)
      expect_s3_class(plan, "data.frame")
      expect_true(any(nzchar(trimws(plan$plan), keepNA = TRUE), na.rm = TRUE))
    }
  })
})
