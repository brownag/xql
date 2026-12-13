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
  xql_read_arrow_stream(xql_as_nanoarrow_array_stream(query))
}

xql_read_arrow_stream <- function(stream) {
  reader <- arrow::RecordBatchReader$import_from_c(stream)
  reader$read_table()
}

#' @exportS3Method arrow::as_arrow_table
as_arrow_table.tbl_xql_connection <- function(x, ..., schema = NULL) {
  table <- xql_as_arrow_table(x)
  if (!is.null(schema)) {
    table <- table$cast(arrow::as_schema(schema))
  }
  table
}

#' @exportS3Method nanoarrow::as_nanoarrow_array_stream
as_nanoarrow_array_stream.tbl_xql_connection <- function(x, ..., schema = NULL) {
  stream <- xql_as_nanoarrow_array_stream(x)
  if (is.null(schema)) {
    return(stream)
  }

  schema <- arrow::as_schema(nanoarrow::as_nanoarrow_schema(schema))
  native <- arrow::as_schema(nanoarrow::infer_nanoarrow_schema(stream))
  if (schema$Equals(native, check_metadata = TRUE)) {
    return(stream)
  }

  # nanoarrow's fallback forwards schema to a stream reader that requires NULL.
  table <- xql_read_arrow_stream(stream)$cast(schema)
  nanoarrow::as_nanoarrow_array_stream(table)
}
