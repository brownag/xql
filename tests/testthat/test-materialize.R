test_that("output methods register when their packages load after xql", {
  load_xql <- if (pkgload::is_dev_package("xql")) {
    path <- deparse1(getNamespaceInfo("xql", "path"))
    paste0("pkgload::load_all(", path, ", export_all = FALSE, quiet = TRUE)")
  } else {
    "library(xql)"
  }
  libraries <- paste(deparse(.libPaths()), collapse = " ")
  script <- paste0(
    ".libPaths(", libraries, "); ", load_xql, "; ",
    "stopifnot(!any(c('arrow', 'nanoarrow', 'stars') %in% loadedNamespaces()), ",
    "!reticulate::py_available(initialize = FALSE)); ",
    "for (pkg in c('arrow', 'nanoarrow')) { ",
    "if (!length(find.package(pkg, quiet = TRUE))) next; ",
    "ns <- loadNamespace(pkg); generic <- paste0('as_', if (pkg == 'arrow') ",
    "'arrow_table' else 'nanoarrow_array_stream'); ",
    "stopifnot(identical(getS3method(generic, 'tbl_xql_connection', envir = ns), ",
    "getFromNamespace(paste0(generic, '.tbl_xql_connection'), 'xql'))) }; ",
    "stopifnot(!reticulate::py_available(initialize = FALSE))"
  )
  output <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", "-e", shQuote(script)),
    stdout = TRUE,
    stderr = TRUE
  ))
  expect_null(attr(output, "status"), info = paste(output, collapse = "\n"))
})

test_that("public output APIs materialize a lazy NetCDF query", {
  skip_if_no_xql()
  path <- tempfile(fileext = ".nc")
  on.exit(unlink(path))
  dataset <- reticulate::py_eval(
    r"(
__import__('xarray').Dataset(
    {'v': (('y', 'x'), [[11, 12, 13], [21, 22, 23]])},
    coords={'y': [10, 20], 'x': [100, 120, 140]},
)
)",
    convert = FALSE
  )
  dataset$to_netcdf(path, engine = "netcdf4")
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn), add = TRUE, after = FALSE)
  query <- xql_open(conn, path, "grid") |>
    dplyr::filter(x >= 120) |>
    dplyr::arrange(y, x) |>
    dplyr::select(y, x, v)
  expect_s3_class(query, "tbl_xql_connection")
  expected <- data.frame(y = c(10, 10, 20, 20), x = c(120, 140, 120, 140),
                        v = c(12, 13, 22, 23))
  native <- arrow::schema(y = arrow::int64(), x = arrow::int64(), v = arrow::int64())
  cast <- arrow::schema(y = arrow::int64(), x = arrow::int64(), v = arrow::float64())

  table <- arrow::as_arrow_table(query)
  expect_s3_class(table, "Table")
  expect_true(table$schema$Equals(native))
  expect_equal(as.data.frame(table), expected)
  table <- arrow::as_arrow_table(query, schema = cast)
  expect_true(table$schema$Equals(cast))
  expect_identical(as.data.frame(table)$v, expected$v)

  for (schema in list(NULL, native, cast)) {
    stream <- nanoarrow::as_nanoarrow_array_stream(query, schema = schema)
    expect_s3_class(stream, "nanoarrow_array_stream")
    table <- arrow::as_arrow_table(stream)
    expect_true(table$schema$Equals(if (is.null(schema)) native else schema))
    expect_equal(as.data.frame(table), expected)
  }
  incompatible <- arrow::schema(v = arrow::float64())
  expect_error(arrow::as_arrow_table(query, schema = incompatible), "incompatible schemas")
  expect_error(
    nanoarrow::as_nanoarrow_array_stream(query, schema = incompatible),
    "incompatible schemas"
  )

  cube <- xql::xql_as_stars(query)
  expect_s3_class(cube, "stars")
  expect_named(cube, "v")
  expect_identical(dim(cube), c(y = 2L, x = 2L))
  expect_equal(stars::st_get_dimension_values(cube, "y", where = "center"), c(10, 20))
  expect_equal(stars::st_get_dimension_values(cube, "x", where = "center"), c(120, 140))
  expect_equal(as.vector(cube$v), c(12, 22, 13, 23))
})
