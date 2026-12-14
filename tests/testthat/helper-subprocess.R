xql_subprocess_library <- local({
  source_library <- NULL

  function() {
    package_path <- getNamespaceInfo("xql", "path")
    if (file.exists(file.path(package_path, "Meta", "package.rds"))) {
      return(dirname(package_path))
    }

    if (is.null(source_library)) {
      library_path <- tempfile("xql-test-library-")
      dir.create(library_path)
      output <- suppressWarnings(system2(
        file.path(R.home("bin"), "R"),
        c("CMD", "INSTALL", "-l", shQuote(library_path), shQuote(package_path)),
        env = paste0("R_LIBS=", shQuote(paste(.libPaths(), collapse = .Platform$path.sep))),
        stdout = TRUE,
        stderr = TRUE
      ))
      if (!is.null(attr(output, "status"))) {
        stop("Could not install xql for subprocess tests:\n",
             paste(output, collapse = "\n"), call. = FALSE)
      }
      source_library <<- library_path
    }

    source_library
  }
})

expect_xql_subprocess <- function(script) {
  library_path <- xql_subprocess_library()
  libraries <- deparse1(c(library_path, .libPaths()))
  script <- paste0(
    ".libPaths(", libraries, "); ",
    "library(xql, lib.loc = ", deparse1(library_path), "); ",
    script
  )
  output <- suppressWarnings(system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", "-e", shQuote(script)),
    stdout = TRUE,
    stderr = TRUE
  ))
  expect_null(attr(output, "status"), info = paste(output, collapse = "\n"))
}
