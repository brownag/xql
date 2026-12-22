xql_arrow_stream <- function(producer, micros = FALSE) {
  pyarrow <- reticulate::import("pyarrow", convert = FALSE)
  reader <- pyarrow$RecordBatchReader$from_stream(producer)
  if (micros) {
    reader <- xql_micros_reader(pyarrow, reader)
  }
  stream <- nanoarrow::nanoarrow_allocate_array_stream()
  # Keep the address exact when passing it to PyArrow's C Stream export.
  builtins <- reticulate::import_builtins(convert = FALSE)
  address <- builtins$int(nanoarrow::nanoarrow_pointer_addr_chr(stream))
  export <- reticulate::py_get_attr(reader, "_export_to_c")
  export(address)
  stream
}

# POSIXct cannot hold nanoseconds, and converting int64 nanosecond counts warns
# about lost precision. For R data frames, cast nanosecond timestamps to
# microseconds in PyArrow; the unsafe cast truncates sub-microsecond parts.
xql_micros_reader <- function(pyarrow, reader) {
  cast <- reticulate::py_eval(
    "lambda pa, r: (lambda s: r if s.equals(r.schema) else pa.RecordBatchReader.from_batches(
       s, (b.cast(s, safe=False) for b in r)))(pa.schema(
       [f.with_type(pa.timestamp('us', f.type.tz))
        if pa.types.is_timestamp(f.type) and f.type.unit == 'ns' else f
        for f in r.schema], metadata=r.schema.metadata))",
    convert = FALSE
  )
  cast(pyarrow, reader)
}

xql_as_nanoarrow_array_stream <- function(query) {
  xql_arrow_stream(xql_query_dataframe(query))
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
