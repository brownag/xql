test_that("dbplyr renders filters and grouped summaries without Python", {
  initialized <- reticulate::py_available(initialize = FALSE)
  con <- dbplyr::simulate_dbi("xql_connection")
  expect_identical(dbplyr::dbplyr_edition(con), 2L)

  query <- dbplyr::lazy_frame(group = "a", `odd"name` = 2, con = con) |>
    dplyr::filter(`odd"name` >= 2) |>
    dplyr::group_by(group) |>
    dplyr::summarise(avg = mean(`odd"name`, na.rm = TRUE))
  sql <- as.character(dbplyr::sql_render(query))
  expect_match(sql, 'WHERE ("odd""name" >= 2.0)', fixed = TRUE)
  expect_match(sql, 'AVG("odd""name")', fixed = TRUE)
  expect_match(sql, 'GROUP BY "group"', fixed = TRUE)
  expect_identical(reticulate::py_available(initialize = FALSE), initialized)
})
