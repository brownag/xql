xql_arrow_stream <- function(producer) {
  pyarrow <- reticulate::import("pyarrow", convert = FALSE)
  reader <- pyarrow$RecordBatchReader$from_stream(producer)
  stream <- nanoarrow::nanoarrow_allocate_array_stream()
  # Keep the address exact when passing it to PyArrow's C Stream export.
  builtins <- reticulate::import_builtins(convert = FALSE)
  address <- builtins$int(nanoarrow::nanoarrow_pointer_addr_chr(stream))
  export <- reticulate::py_get_attr(reader, "_export_to_c")
  export(address)
  stream
}

xql_as_nanoarrow_array_stream <- function(query) {
  conn <- dbplyr::remote_con(query)
  result <- DBI::dbSendQuery(conn, as.character(dbplyr::sql_render(query)))
  on.exit(DBI::dbClearResult(result))
  xql_arrow_stream(result@state$query)
}

xql_as_arrow_table <- function(query) {
  stream <- xql_as_nanoarrow_array_stream(query)
  reader <- arrow::RecordBatchReader$import_from_c(stream)
  reader$read_table()
}
