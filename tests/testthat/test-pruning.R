test_that("native-coordinate filters skip source value chunks", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    unfiltered <- dplyr::select(grid, value)
    filtered <- dplyr::select(dplyr::filter(grid, x < 2L), value)
    counter$reset()
    dplyr::collect(unfiltered)
    unfiltered_reads <- counter$count()
    counter$reset()
    rows <- dplyr::collect(filtered)
    filtered_reads <- counter$count()
    counts <- sprintf("unfiltered: %d; filtered: %d", unfiltered_reads, filtered_reads)

    expect_equal(sort(rows$value, na.last = TRUE), c(0, 1, 2, 3, 4, 5))
    if (unfiltered_reads <= 0L || filtered_reads <= 0L) {
      fail(paste("Value-chunk instrumentation recorded no reads for a scan;", counts))
    } else {
      expect_true(
        filtered_reads < unfiltered_reads,
        info = paste("No measured reduction in value-chunk reads;", counts)
      )
    }
  })
})
