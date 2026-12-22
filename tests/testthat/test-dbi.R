dbi_fixture <- function() {
  skip_if_no_xql()
  dataset <- reticulate::py_eval(
    r"(
__import__('xarray').Dataset(
    {
        'v': ('i', [2, 4, 6, 8, 10]),
        'group': ('i', ['a', 'a', 'b', 'a', 'b']),
        'odd"name': ('i', [1, 2, 3, 4, 5]),
    },
    coords={'i': [0, 1, 2, 3, 4]},
)
)",
    convert = FALSE
  )
  conn <- xql_connect()
  xql_register(conn, "toy table", dataset)
  conn
}

test_that("DBI fetches preserve cursor position and column types", {
  conn <- dbi_fixture()
  on.exit(DBI::dbDisconnect(conn))
  res <- DBI::dbSendQuery(conn, 'SELECT v FROM "toy table" ORDER BY i')
  on.exit(DBI::dbClearResult(res), add = TRUE, after = FALSE)

  schema_only <- DBI::dbFetch(res, n = 0)
  expect_named(schema_only, "v")
  expect_equal(nrow(schema_only), 0L)
  expect_false(DBI::dbHasCompleted(res))
  first <- DBI::dbFetch(res, n = 2)
  expect_equal(first$v, c(2, 4))
  expect_identical(schema_only, first[0L, , drop = FALSE])
  expect_identical(DBI::dbFetch(res, n = 0), schema_only)
  expect_equal(DBI::dbFetch(res, n = 2)$v, c(6, 8))
  expect_false(DBI::dbHasCompleted(res))
  expect_equal(DBI::dbFetch(res)$v, 10)
  expect_true(DBI::dbHasCompleted(res))
  expect_identical(DBI::dbFetch(res, n = 5), schema_only)

  empty <- DBI::dbSendQuery(conn, 'SELECT v FROM "toy table" WHERE FALSE')
  on.exit(DBI::dbClearResult(empty), add = TRUE, after = FALSE)
  expect_identical(DBI::dbFetch(empty, n = Inf), schema_only)
  expect_true(DBI::dbHasCompleted(empty))
})

test_that("clear and disconnect invalidate query results", {
  conn <- dbi_fixture()
  statement <- 'SELECT v FROM "toy table"'
  cleared <- DBI::dbSendQuery(conn, statement)
  active <- DBI::dbSendQuery(conn, statement)
  expect_true(DBI::dbIsValid(conn))
  expect_true(DBI::dbIsValid(cleared))
  expect_true(DBI::dbClearResult(cleared))
  expect_false(DBI::dbIsValid(cleared))
  for (method in list(DBI::dbFetch, DBI::dbHasCompleted, DBI::dbGetRowCount,
                      DBI::dbGetStatement, DBI::dbGetInfo, DBI::dbColumnInfo)) {
    expect_error(method(cleared), "Result is closed")
  }
  expect_true(DBI::dbIsValid(active))
  expect_identical(ls(conn@state$results), active@state$id)
  # A result read to the end leaves the registry without a clear.
  read <- DBI::dbSendQuery(conn, statement)
  DBI::dbFetch(read)
  expect_true(DBI::dbHasCompleted(read))
  expect_identical(ls(conn@state$results), active@state$id)
  expect_true(DBI::dbDisconnect(conn))
  # Disconnecting releases the stream of a result left open.
  expect_null(active@state$buffer)
  expect_length(ls(conn@state$results), 0L)
  expect_false(DBI::dbIsValid(conn))
  expect_false(DBI::dbIsValid(active))
  expect_error(DBI::dbFetch(active), "Result is closed")
  expect_error(DBI::dbSendQuery(conn, statement), "Connection is closed")
  expect_true(DBI::dbClearResult(active))
})

test_that("disconnect closes the connection when a release fails", {
  conn <- dbi_fixture()
  statement <- 'SELECT v FROM "toy table"'
  broken <- DBI::dbSendQuery(conn, statement)
  other <- DBI::dbSendQuery(conn, statement)
  broken@state$buffer <- list(close = function() stop("boom"))
  expect_warning(DBI::dbDisconnect(conn), "Could not release a result: boom")
  expect_false(DBI::dbIsValid(conn))
  expect_null(other@state$buffer)
  expect_true(DBI::dbClearResult(broken))
})

test_that("disconnect releases every result when warnings are errors", {
  conn <- dbi_fixture()
  statement <- 'SELECT v FROM "toy table"'
  # Several open results, so some are released after the failing one
  # whatever order the registry returns them in.
  broken <- DBI::dbSendQuery(conn, statement)
  others <- lapply(1:5, function(i) DBI::dbSendQuery(conn, statement))
  broken@state$buffer <- list(close = function() stop("boom"))
  old <- options(warn = 2)
  on.exit(options(old), add = TRUE)
  expect_error(DBI::dbDisconnect(conn), "boom")
  expect_false(DBI::dbIsValid(conn))
  for (res in others) expect_null(res@state$buffer)
})

test_that("dbplyr filters and groups a registered Dataset", {
  conn <- dbi_fixture()
  on.exit(DBI::dbDisconnect(conn))
  tbl <- dplyr::tbl(conn, "toy table")
  expect_s3_class(tbl, "tbl_xql_connection")
  expect_true('odd"name' %in% colnames(tbl))
  result <- tbl |>
    dplyr::filter(`odd"name` >= 2) |>
    dplyr::group_by(group) |>
    dplyr::summarise(avg = mean(v, na.rm = TRUE)) |>
    dplyr::arrange(group) |>
    dplyr::collect()

  expect_equal(result$group, c("a", "b"))
  expect_equal(result$avg, c(6, 8))
})

test_that("registration rejects names DataFusion cannot look up", {
  conn <- dbi_fixture()
  on.exit(DBI::dbDisconnect(conn))
  dataset <- reticulate::py_eval(
    "__import__('xarray').Dataset({'v': ('i', [1])})", convert = FALSE
  )
  expect_error(xql_register(conn, "xql.netcdf.abc", dataset), "without dots")
  expect_error(xql_register(conn, "Abc", dataset), "must be lowercase")
})

test_that("DBI fetches return plain R data frames with Arrow-derived types", {
  conn <- dbi_fixture()
  on.exit(DBI::dbDisconnect(conn))
  sql <- 'SELECT i, v, "group", "odd""name" FROM "toy table" ORDER BY i'
  rows <- DBI::dbGetQuery(conn, sql)
  expect_s3_class(rows, "data.frame")
  expect_false(inherits(rows, "python.builtin.object"))
  expect_named(rows, c("i", "v", "group", 'odd"name'))
  expect_type(rows$v, "double")
  expect_type(rows$group, "character")
  expect_equal(rows$`odd"name`, 1:5 + 0)
  expect_identical(rownames(rows), as.character(1:5))

  empty <- DBI::dbGetQuery(conn, paste(sql, "LIMIT 0"))
  expect_named(empty, names(rows))
  expect_identical(vapply(empty, typeof, ""), vapply(rows, typeof, ""))
})

chunked_fixture <- function() {
  skip_if_no_xql()
  dataset <- reticulate::py_eval(
    r"(
__import__('xarray').Dataset(
    {'v': ('i', list(range(12))), 'w': ('i', [str(k) for k in range(12)])},
    coords={'i': list(range(12))},
).chunk({'i': 3})
)",
    convert = FALSE
  )
  conn <- xql_connect()
  xql_register(conn, "chunked", dataset)
  conn
}

test_that("chunked fetches match a full fetch and track completion", {
  conn <- chunked_fixture()
  on.exit(DBI::dbDisconnect(conn))
  statement <- "SELECT v, w FROM chunked ORDER BY i"
  full <- DBI::dbGetQuery(conn, statement)

  res <- DBI::dbSendQuery(conn, statement)
  on.exit(DBI::dbClearResult(res), add = TRUE, after = FALSE)
  a <- DBI::dbFetch(res, n = 5)
  expect_false(DBI::dbHasCompleted(res))
  b <- DBI::dbFetch(res, n = 5)
  expect_false(DBI::dbHasCompleted(res))
  c <- DBI::dbFetch(res, n = -1)
  expect_true(DBI::dbHasCompleted(res))
  expect_identical(rbind(a, b, c), full)
  expect_equal(c(nrow(a), nrow(b), nrow(c)), c(5L, 5L, 2L))

  exact <- DBI::dbSendQuery(conn, statement)
  on.exit(DBI::dbClearResult(exact), add = TRUE, after = FALSE)
  expect_equal(nrow(DBI::dbFetch(exact, n = 12)), 12L)
  expect_true(DBI::dbHasCompleted(exact))
})

test_that("clearing mid-stream releases the result", {
  conn <- chunked_fixture()
  on.exit(DBI::dbDisconnect(conn))
  res <- DBI::dbSendQuery(conn, "SELECT v FROM chunked ORDER BY i")
  expect_equal(DBI::dbFetch(res, n = 2)$v, c(0, 1))
  expect_true(DBI::dbClearResult(res))
  expect_error(DBI::dbFetch(res), "Result is closed")
})

test_that("dbClearResult drops query and buffer references after post-EOF reads", {
  conn <- dbi_fixture()
  on.exit(DBI::dbDisconnect(conn))
  res <- DBI::dbSendQuery(conn, 'SELECT v, "group" FROM "toy table" ORDER BY i')
  on.exit(DBI::dbClearResult(res), add = TRUE, after = FALSE)

  rows <- DBI::dbFetch(res)
  expect_true(DBI::dbHasCompleted(res))
  eof_rows <- DBI::dbFetch(res)
  expect_identical(eof_rows, rows[0L, , drop = FALSE])
  expect_named(eof_rows, c("v", "group"))
  expect_equal(nrow(eof_rows), 0L)

  expect_true(DBI::dbClearResult(res))
  expect_null(res@state$query)
  expect_null(res@state$buffer)
  expect_false(DBI::dbIsValid(res))
  expect_true(DBI::dbClearResult(res))
  expect_null(res@state$query)
  expect_null(res@state$buffer)
})

test_that("a failed pull loses no rows on retry", {
  conn <- chunked_fixture()
  on.exit(DBI::dbDisconnect(conn))
  # Unordered, so each chunk arrives as its own batch.
  res <- DBI::dbSendQuery(conn, "SELECT v FROM chunked")
  on.exit(DBI::dbClearResult(res), add = TRUE, after = FALSE)

  pull <- xql_pull_batch
  calls <- 0L
  local_mocked_bindings(xql_pull_batch = function(stream, convert) {
    calls <<- calls + 1L
    if (calls == 2L) stop("pull failed")
    pull(stream, convert)
  })
  expect_error(DBI::dbFetch(res, n = -1), "pull failed")
  expect_equal(sort(DBI::dbFetch(res, n = -1)$v), 0:11 + 0)
})

test_that("a failed probe-ahead pull still returns the fetched rows", {
  conn <- chunked_fixture()
  on.exit(DBI::dbDisconnect(conn))
  # Unordered, so each 3-row chunk arrives as its own batch.
  res <- DBI::dbSendQuery(conn, "SELECT v FROM chunked")
  on.exit(DBI::dbClearResult(res), add = TRUE, after = FALSE)

  pull <- xql_pull_batch
  calls <- 0L
  local_mocked_bindings(xql_pull_batch = function(stream, convert) {
    calls <<- calls + 1L
    if (calls == 2L) stop("pull failed")
    pull(stream, convert)
  })
  first <- DBI::dbFetch(res, n = 3)
  expect_equal(nrow(first), 3L)
  expect_false(DBI::dbHasCompleted(res))
  expect_error(DBI::dbFetch(res, n = -1), "pull failed")
  rest <- DBI::dbFetch(res, n = -1)
  expect_equal(sort(c(first$v, rest$v)), 0:11 + 0)
})

test_that("fetching a prefix reads fewer chunks than a full fetch", {
  skip_if_no_xql()
  with_pruning_fixture(function(grid, counter) {
    conn <- dbplyr::remote_con(grid)
    run <- function(n, statement = 'SELECT "value" FROM pruning_grid') {
      counter$reset()
      res <- DBI::dbSendQuery(conn, statement)
      on.exit(DBI::dbClearResult(res))
      rows <- DBI::dbFetch(res, n = n)
      list(rows = rows, reads = counter$count())
    }
    small <- run(2)
    full <- run(-1)
    expect_equal(nrow(small$rows), 2L)
    expect_true(all(small$rows$value %in% full$rows$value))
    expect_equal(nrow(full$rows), 24L)
    expect_lt(small$reads, full$reads)

    # A sort must see every row first, so an ordered prefix reads all chunks.
    ordered <- 'SELECT "value" FROM pruning_grid ORDER BY "x"'
    small <- run(2, ordered)
    expect_equal(small$rows$value, c(0, 1))
    expect_equal(small$reads, full$reads)
  })
})

ns_times_fixture <- function(times) {
  dataset <- reticulate::py_eval(sprintf(r"(__import__('xarray').Dataset(
    {'v': (('time',), [1.0, 2.0])},
    coords={'time': __import__('numpy').array([%s], dtype='datetime64[ns]')},
  ))", paste0("'", times, "'", collapse = ", ")), convert = FALSE)
  conn <- xql_connect()
  xql_register(conn, "times", dataset)
  conn
}

test_that("microsecond-resolution timestamps collect as POSIXct without warnings", {
  skip_if_no_xql()
  conn <- ns_times_fixture(c("2024-01-01T00:00:00.000001", "2024-01-02T12:30:00.25"))
  on.exit(DBI::dbDisconnect(conn))

  expect_no_warning(rows <- dplyr::collect(dplyr::arrange(dplyr::tbl(conn, "times"), time)))
  expect_s3_class(rows$time, "POSIXct")
  start <- as.numeric(as.POSIXct("2024-01-01", tz = "UTC"))
  expect_equal(round((as.numeric(rows$time) - start) * 1e6), c(1, 131400250000))

  if (requireNamespace("arrow", quietly = TRUE)) {
    table <- arrow::as_arrow_table(dplyr::tbl(conn, "times"))
    expect_identical(table$schema$time$type$unit(), 3L)
  }
})

test_that("NaN values do not count as truncated time precision", {
  skip_if_no_xql()
  table <- reticulate::py_eval(r"((lambda pa: pa.table({
    't': pa.array([1000, 2000], pa.timestamp('ns')),
    'x': pa.array([float('nan'), 1.0]),
  }))(__import__('pyarrow')))", convert = FALSE)
  expect_no_warning(rows <- xql_table_to_data_frame(table))
  expect_true(is.nan(rows$x[[1]]))
})

test_that("truncating sub-microsecond timestamps warns once per result", {
  skip_if_no_xql()
  conn <- ns_times_fixture(c("2024-01-01T00:00:00.000001500", "2024-01-02T12:30:00.25"))
  on.exit(DBI::dbDisconnect(conn))

  expect_warning(
    rows <- dplyr::collect(dplyr::arrange(dplyr::tbl(conn, "times"), time)),
    "Sub-microsecond"
  )
  start <- as.numeric(as.POSIXct("2024-01-01", tz = "UTC"))
  # Microseconds survive; the sub-microsecond 500 ns are truncated.
  expect_equal(round((as.numeric(rows$time) - start) * 1e6), c(1, 131400250000))

  res <- DBI::dbSendQuery(conn, "SELECT time FROM times ORDER BY time")
  on.exit(DBI::dbClearResult(res), add = TRUE, after = FALSE)
  expect_warning(DBI::dbFetch(res, n = 1), "Sub-microsecond")
  expect_no_warning(DBI::dbFetch(res))
})

test_that("an escalated truncation warning loses no rows", {
  skip_if_no_xql()
  dataset <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'v': (('time',), list(range(12)))},
    coords={'time': __import__('numpy').datetime64('2024-01-01', 'ns') +
      __import__('numpy').arange(12) * 1001},
  ).chunk({'time': 3}))", convert = FALSE)
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  xql_register(conn, "chunked_times", dataset)
  res2 <- DBI::dbSendQuery(conn, "SELECT time, v FROM chunked_times")
  on.exit(DBI::dbClearResult(res2), add = TRUE, after = FALSE)

  old <- options(warn = 2)
  expect_error(DBI::dbFetch(res2, n = 4), "Sub-microsecond")
  options(old)
  rows <- rbind(DBI::dbFetch(res2, n = 4), DBI::dbFetch(res2))
  expect_equal(sort(rows$v), 0:11)
  expect_identical(DBI::dbGetRowCount(res2), 12)
})

test_that("nested timestamps and durations convert at microsecond precision", {
  skip_if_no_xql()
  table <- reticulate::py_eval(r"((lambda pa: pa.table({
    's': pa.array([{'t': 2000}], pa.struct([('t', pa.timestamp('ns', 'UTC'))])),
    'l': pa.array([[3000, 4000]], pa.list_(pa.timestamp('ns', 'UTC'))),
    'd': pa.array([5000], pa.duration('ns')),
  }))(__import__('pyarrow')))", convert = FALSE)
  expect_no_warning(rows <- xql_table_to_data_frame(table))
  expect_s3_class(rows$s$t, "POSIXct")
  expect_equal(as.numeric(rows$s$t), 2e-6)
  expect_equal(as.numeric(rows$l[[1]]), c(3e-6, 4e-6))
  expect_equal(as.numeric(rows$d, units = "secs"), 5e-6)
})

test_that("the nanotime option keeps nanosecond precision", {
  skip_if_no_xql()
  skip_if_not_installed("nanotime")
  conn <- ns_times_fixture(c("2024-01-01T00:00:00.000001500", "2024-01-02T12:30:00.25"))
  on.exit(DBI::dbDisconnect(conn))
  old <- options(xql.timestamp = "nanotime")
  on.exit(options(old), add = TRUE)

  expect_no_warning(rows <- dplyr::collect(dplyr::arrange(dplyr::tbl(conn, "times"), time)))
  expect_s4_class(rows$time, "nanotime")
  expect_identical(format(rows$time[1]), "2024-01-01T00:00:00.000001500+00:00")
  res <- DBI::dbSendQuery(conn, "SELECT time FROM times")
  on.exit(DBI::dbClearResult(res), add = TRUE, after = FALSE)
  expect_identical(DBI::dbColumnInfo(res)$type, "nanotime")

  table <- reticulate::py_eval(r"((lambda pa: pa.table({
    's': pa.array([{'t': 2001}], pa.struct([('t', pa.timestamp('ns', 'UTC'))])),
    'l': pa.array([[3001, 4001]], pa.list_(pa.timestamp('ns', 'UTC'))),
    'd': pa.array([5001], pa.duration('ns')),
    'n': pa.array([7], pa.int64()),
  }))(__import__('pyarrow')))", convert = FALSE)
  nested <- xql_table_to_data_frame(table)
  expect_identical(as.character(bit64::as.integer64(nested$s$t)), "2001")
  expect_identical(as.character(bit64::as.integer64(nested$l[[1]])), c("3001", "4001"))
  expect_s4_class(nested$d, "nanoduration")
  expect_identical(as.character(bit64::as.integer64(nested$d)), "5001")
  # Plain int64 columns are not touched.
  expect_identical(nested$n, 7)
})

test_that("the time representation is fixed when the query is sent", {
  skip_if_no_xql()
  skip_if_not_installed("nanotime")
  conn <- ns_times_fixture(c("2024-01-01T00:00:00.000001500", "2024-01-02T12:30:00.25"))
  on.exit(DBI::dbDisconnect(conn))
  old <- options(xql.timestamp = "nanotime")
  on.exit(options(old), add = TRUE)
  res <- DBI::dbSendQuery(conn, "SELECT time FROM times ORDER BY time")
  on.exit(DBI::dbClearResult(res), add = TRUE, after = FALSE)
  options(xql.timestamp = "POSIXct")
  expect_identical(DBI::dbColumnInfo(res)$type, "nanotime")
  expect_s4_class(DBI::dbFetch(res, n = 1)$time, "nanotime")
  expect_s4_class(DBI::dbFetch(res)$time, "nanotime")
  expect_s4_class(DBI::dbFetch(res)$time, "nanotime")

  options(xql.timestamp = "seconds")
  expect_error(DBI::dbSendQuery(conn, "SELECT time FROM times"), "must be")
})

test_that("missing list elements stay missing under nanotime", {
  skip_if_no_xql()
  skip_if_not_installed("nanotime")
  old <- options(xql.timestamp = "nanotime")
  on.exit(options(old))
  table <- reticulate::py_eval(r"((lambda pa: pa.table({
    'l': pa.array([[1001], None, []], pa.list_(pa.timestamp('ns', 'UTC'))),
  }))(__import__('pyarrow')))", convert = FALSE)
  rows <- xql_table_to_data_frame(table)
  expect_null(rows$l[[2]])
  expect_length(rows$l[[3]], 0L)
  expect_identical(as.character(bit64::as.integer64(rows$l[[1]])), "1001")
})

test_that("the xql.timestamp option is validated", {
  skip_if_no_xql()
  old <- options(xql.timestamp = "seconds")
  on.exit(options(old))
  table <- reticulate::py_eval("__import__('pyarrow').table({'v': [1]})", convert = FALSE)
  expect_error(xql_table_to_data_frame(table), "must be")
  options(xql.timestamp = "nanotime")
  local_mocked_bindings(requireNamespace = function(...) FALSE, .package = "base")
  expect_error(xql_table_to_data_frame(table), "install.packages")
})

test_that("DBI metadata methods describe tables and results", {
  skip_if_no_xql()
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  expect_identical(DBI::dbListTables(conn), character(0))
  xql_register(conn, "grid", xql_dataset(v = c(1, 2, 3), coords = list(i = 1:3)))
  multi <- reticulate::py_eval(r"(__import__('xarray').Dataset(
    {'a': (('i',), [1.0, 2.0]), 'b': (('j',), [3.0])}, coords={'i': [1, 2], 'j': [1]}))",
    convert = FALSE)
  xql_register(conn, "multi", multi)

  expect_identical(DBI::dbListTables(conn), c("grid", "multi.i", "multi.j"))
  expect_true(DBI::dbExistsTable(conn, "grid"))
  expect_true(DBI::dbExistsTable(conn, "multi.i"))
  expect_true(DBI::dbExistsTable(conn, DBI::Id(schema = "multi", table = "j")))
  expect_true(DBI::dbExistsTable(conn, DBI::Id(table = "grid")))
  expect_false(DBI::dbExistsTable(conn, "missing"))
  expect_false(DBI::dbExistsTable(conn, DBI::Id(schema = "public", table = "multi.i")))
  expect_true(DBI::dbExistsTable(conn, DBI::Id(catalog = "datafusion", schema = "public", table = "grid")))
  expect_error(DBI::dbExistsTable(conn, DBI::Id(catalog = "missing", schema = "public", table = "grid")),
               "default catalog")

  info <- DBI::dbGetInfo(conn)
  expect_identical(info$dbname, "xarray-sql")
  expect_true(nzchar(info$db.version))

  statement <- "SELECT i, v FROM grid ORDER BY i"
  res <- DBI::dbSendQuery(conn, statement)
  on.exit(DBI::dbClearResult(res), add = TRUE, after = FALSE)
  expect_identical(DBI::dbGetStatement(res), statement)
  expect_identical(DBI::dbColumnInfo(res)$name, c("i", "v"))
  expect_identical(DBI::dbColumnInfo(res)$type[[2L]], "numeric")
  expect_identical(DBI::dbGetRowCount(res), 0)
  DBI::dbFetch(res, n = 2)
  expect_identical(DBI::dbGetRowCount(res), 2)
  expect_identical(DBI::dbGetInfo(res)$row.count, 2)
  DBI::dbFetch(res)
  expect_identical(DBI::dbGetRowCount(res), 3)
  expect_true(DBI::dbGetInfo(res)$has.completed)

  DBI::dbDisconnect(conn)
  expect_error(DBI::dbListTables(conn), "Connection is closed")
})
