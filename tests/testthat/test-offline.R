test_that("loading xql leaves Python uninitialized", {
  load_xql <- if (pkgload::is_dev_package("xql")) {
    path <- deparse1(getNamespaceInfo("xql", "path"))
    paste0("pkgload::load_all(", path, ", quiet = TRUE)")
  } else {
    "library(xql)"
  }
  libraries <- paste(deparse(.libPaths()), collapse = " ")
  script <- paste0(
    ".libPaths(", libraries, "); ", load_xql, "; ",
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
