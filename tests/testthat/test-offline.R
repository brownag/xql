test_that("loading xql leaves Python uninitialized", {
  expect_xql_subprocess(
    "stopifnot(!reticulate::py_available(initialize = FALSE))"
  )
})

test_that("Python integration opt-in is checked before Python import", {
  testthat::local_mocked_bindings(
    import = function(...) stop("Python import attempted"),
    .package = "reticulate"
  )

  python_initialized <- reticulate::py_available(initialize = FALSE)
  previous_opt_in <- Sys.getenv("XQL_RUN_PYTHON_TESTS", unset = NA_character_)
  Sys.setenv(XQL_RUN_PYTHON_TESTS = "false")
  result <- tryCatch(skip_if_no_xql(), skip = identity, finally = {
    if (is.na(previous_opt_in)) {
      Sys.unsetenv("XQL_RUN_PYTHON_TESTS")
    } else {
      Sys.setenv(XQL_RUN_PYTHON_TESTS = previous_opt_in)
    }
  })
  expect_s3_class(result, "skip")
  expect_identical(
    reticulate::py_available(initialize = FALSE),
    python_initialized
  )
})
