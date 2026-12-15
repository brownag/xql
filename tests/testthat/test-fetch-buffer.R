df_rows <- function(v) {
  data.frame(v = as.numeric(v))
}

fake_buffer <- function(steps, empty = df_rows(numeric(0))) {
  i <- 0L
  close_calls <- 0L
  pull <- function() {
    i <<- i + 1L
    if (i > length(steps)) {
      return(NULL)
    }
    step <- steps[[i]]
    if (is.function(step)) step() else step
  }
  buf <- xql_fetch_buffer(
    pull = pull,
    empty = function() empty,
    close = function() close_calls <<- close_calls + 1L
  )
  list(
    buffer = buf,
    pulls = function() i,
    closed = function() close_calls > 0L,
    close_calls = function() close_calls
  )
}

test_that("empty stream completes immediately and closes adapter", {
  fb <- fake_buffer(list())
  rows <- fb$buffer$take(-1)
  expect_identical(rows, df_rows(numeric(0)))
  expect_true(fb$buffer$done())
  expect_true(fb$closed())
  expect_equal(fb$close_calls(), 1L)
})

test_that("take(0) returns schema without pulling or clearing pending error", {
  fb <- fake_buffer(list(df_rows(1:3)))
  zero <- fb$buffer$take(0)
  expect_identical(zero, df_rows(numeric(0)))
  expect_equal(fb$pulls(), 0L)
  expect_false(fb$buffer$done())

  first <- fb$buffer$take(1)
  expect_equal(first$v, 1)
  expect_equal(fb$pulls(), 1L)
  expect_false(fb$buffer$done())

  buffered_zero <- fb$buffer$take(0)
  expect_identical(buffered_zero, first[0L, , drop = FALSE])
  expect_equal(fb$pulls(), 1L)
  expect_false(fb$buffer$done())
})

test_that("partial batch slicing advances offset and resets rownames", {
  fb <- fake_buffer(list(df_rows(1:5)))

  a <- fb$buffer$take(2)
  expect_equal(a$v, c(1, 2))
  expect_identical(rownames(a), c("1", "2"))
  expect_false(fb$buffer$done())

  b <- fb$buffer$take(2)
  expect_equal(b$v, c(3, 4))
  expect_identical(rownames(b), c("1", "2"))
  expect_false(fb$buffer$done())

  c <- fb$buffer$take(2)
  expect_equal(c$v, 5)
  expect_identical(rownames(c), "1")
  expect_true(fb$buffer$done())
  expect_true(fb$closed())
})

test_that("multi-batch spanning and exact boundary probing preserve order", {
  fb <- fake_buffer(list(df_rows(1:2), df_rows(3:4), df_rows(5:6)))
  head_rows <- fb$buffer$take(5)
  expect_equal(head_rows$v, 1:5 + 0)
  expect_identical(rownames(head_rows), as.character(1:5))
  expect_false(fb$buffer$done())

  tail_rows <- fb$buffer$take(-1)
  expect_equal(tail_rows$v, 6)
  expect_identical(rownames(tail_rows), "1")
  expect_true(fb$buffer$done())

  exact <- fake_buffer(list(df_rows(1:3), df_rows(4:6)))
  all_rows <- exact$buffer$take(6)
  expect_equal(all_rows$v, 1:6 + 0)
  expect_true(exact$buffer$done())
  expect_true(exact$closed())
})

test_that("n = -1 and n = Inf drain all batches, and post-EOF fetches are no-ops", {
  for (n in c(-1, Inf)) {
    fb <- fake_buffer(list(df_rows(1:2), df_rows(3:5)))
    rows <- fb$buffer$take(n)
    expect_equal(rows$v, 1:5 + 0)
    expect_true(fb$buffer$done())
    expect_true(fb$closed())

    pulls_at_eof <- fb$pulls()
    expect_identical(fb$buffer$take(5), df_rows(numeric(0)))
    expect_identical(fb$buffer$take(-1), df_rows(numeric(0)))
    expect_equal(fb$pulls(), pulls_at_eof)
  }
})

test_that("mid-stream and all-empty 0-row batches are skipped cleanly", {
  fb <- fake_buffer(list(
    df_rows(numeric(0)),
    df_rows(1:2),
    df_rows(numeric(0)),
    df_rows(numeric(0)),
    df_rows(3:4),
    df_rows(numeric(0))
  ))

  first <- fb$buffer$take(2)
  expect_equal(first$v, c(1, 2))
  expect_false(fb$buffer$done())

  second <- fb$buffer$take(2)
  expect_equal(second$v, c(3, 4))
  expect_true(fb$buffer$done())
  expect_true(fb$closed())

  only_empty <- fake_buffer(list(df_rows(numeric(0)), df_rows(numeric(0))))
  expect_identical(only_empty$buffer$take(-1), df_rows(numeric(0)))
  expect_true(only_empty$buffer$done())
  expect_true(only_empty$closed())
})

test_that("failed mid-fetch pull loses no already-pulled rows", {
  fb <- fake_buffer(list(
    df_rows(1:3),
    function() stop("fail"),
    df_rows(4:6)
  ))

  expect_error(fb$buffer$take(-1), "fail")
  expect_false(fb$buffer$done())

  rows <- fb$buffer$take(-1)
  expect_equal(rows$v, 1:6 + 0)
  expect_true(fb$buffer$done())
  expect_true(fb$closed())
})

test_that("failed probe retains rows, ignores take(0), and raises once on next pull", {
  fb <- fake_buffer(list(
    df_rows(1:3),
    function() stop("probe fail"),
    df_rows(4:6)
  ))

  first <- fb$buffer$take(3)
  expect_equal(first$v, 1:3 + 0)
  expect_false(fb$buffer$done())
  pulls_after_probe <- fb$pulls()

  expect_identical(fb$buffer$take(0), df_rows(numeric(0)))
  expect_equal(fb$pulls(), pulls_after_probe)

  expect_error(fb$buffer$take(1), "probe fail")
  expect_equal(fb$pulls(), pulls_after_probe)

  rest <- fb$buffer$take(-1)
  expect_equal(rest$v, 4:6 + 0)
  expect_true(fb$buffer$done())
  expect_true(fb$closed())
})

test_that("close is lazy when unused and idempotent mid-stream", {
  unused <- fake_buffer(list(df_rows(1:3)))
  unused$buffer$close()
  expect_equal(unused$pulls(), 0L)
  expect_true(unused$closed())
  expect_equal(unused$close_calls(), 1L)
  expect_true(unused$buffer$done())

  mid <- fake_buffer(list(df_rows(1:3), df_rows(4:6)))
  expect_equal(mid$buffer$take(2)$v, c(1, 2))
  mid$buffer$close()
  expect_true(mid$closed())
  expect_equal(mid$close_calls(), 1L)
  expect_true(mid$buffer$done())

  mid$buffer$close()
  expect_equal(mid$close_calls(), 1L)
  expect_identical(mid$buffer$take(5), df_rows(numeric(0)))
})

test_that("take rejects invalid n values", {
  fb <- fake_buffer(list())
  for (bad in list(-2, 1.5, NA_real_, "1", c(1, 2), numeric(0))) {
    expect_error(fb$buffer$take(bad), "nonnegative whole number")
  }
})
