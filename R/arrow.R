xql_arrow_stream <- function(producer) {
  pyarrow <- reticulate::import("pyarrow", convert = FALSE)
  xql_export_stream(pyarrow$RecordBatchReader$from_stream(producer))
}

xql_export_stream <- function(reader) {
  stream <- nanoarrow::nanoarrow_allocate_array_stream()
  # Keep the address exact when passing it to PyArrow's C Stream export.
  builtins <- reticulate::import_builtins(convert = FALSE)
  address <- builtins$int(nanoarrow::nanoarrow_pointer_addr_chr(stream))
  export <- reticulate::py_get_attr(reader, "_export_to_c")
  export(address)
  stream
}

# R data frames cannot hold nanoseconds: POSIXct and difftime are doubles. For
# R output, nanosecond timestamp and duration columns, nested ones included,
# are cast in PyArrow to microseconds. A cast that would drop sub-microsecond
# parts is redone unsafely and recorded, so the caller can warn.
xql_r_cast_code <- "
import pyarrow as pa

def _map(t):
    if (pa.types.is_timestamp(t) or pa.types.is_duration(t)) and t.unit == 'ns':
        return pa.timestamp('us', t.tz) if pa.types.is_timestamp(t) else pa.duration('us')
    if pa.types.is_struct(t):
        return pa.struct([f.with_type(_map(f.type)) for f in t])
    if pa.types.is_list(t):
        return pa.list_(t.value_field.with_type(_map(t.value_type)))
    if pa.types.is_large_list(t):
        return pa.large_list(t.value_field.with_type(_map(t.value_type)))
    return t

def r_reader(reader):
    source = reader.schema
    target = pa.schema([f.with_type(_map(f.type)) for f in source], metadata=source.metadata)
    state = {'lost': False}
    if target.equals(source):
        return reader, state
    def batches():
        for batch in reader:
            try:
                yield batch.cast(target)
            except pa.ArrowInvalid:
                state['lost'] = True
                yield batch.cast(target, safe=False)
    return pa.RecordBatchReader.from_batches(target, batches()), state
"

xql_r_cast <- local({
  module <- NULL
  function() {
    if (is.null(module)) {
      builtins <- reticulate::import_builtins(convert = FALSE)
      namespace <- reticulate::dict(convert = FALSE)
      builtins$exec(xql_r_cast_code, namespace)
      module <<- namespace
    }
    module
  }
})

# A stream of R-convertible batches plus a converter that warns once if
# sub-microsecond precision was dropped.
xql_r_stream <- function(producer) {
  pyarrow <- reticulate::import("pyarrow", convert = FALSE)
  reader <- pyarrow$RecordBatchReader$from_stream(producer)
  out <- reticulate::py_get_item(xql_r_cast(), "r_reader")(reader)
  state <- reticulate::py_get_item(out, 1L)
  warned <- FALSE
  check <- function() {
    if (!warned && reticulate::py_to_r(state$get("lost"))) {
      warned <<- TRUE
      warning("Sub-microsecond time precision was truncated; set ",
              "`options(xql.timestamp = \"nanotime\")` to keep it.", call. = FALSE)
    }
  }
  list(stream = xql_export_stream(reticulate::py_get_item(out, 0L)), check = check)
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
