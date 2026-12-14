test_that("native-coordinate filters skip source value chunks", {
  skip_if_no_xql()
  unfiltered <- pruning_scan(filtered = FALSE)
  filtered <- pruning_scan(filtered = TRUE)
  counts <- sprintf("unfiltered: %d; filtered: %d", unfiltered$reads, filtered$reads)

  expect_equal(filtered$values, c(0, 1, 2, 3, 4, 5))
  if (unfiltered$reads <= 0L || filtered$reads <= 0L) {
    fail(paste("Value-chunk instrumentation recorded no reads for a scan;", counts))
  } else {
    expect_true(
      filtered$reads < unfiltered$reads,
      info = paste("No measured reduction in value-chunk reads;", counts)
    )
  }
})
