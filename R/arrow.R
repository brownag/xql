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
# are cast in PyArrow either to microseconds or, for nanotime output, to int64
# counts. A microsecond cast that drops sub-microsecond parts is recorded, so
# the caller can warn. Struct and list nesting is followed. `kinds` mirrors the schema
# with "timestamp" or "duration" at each cast column ("[]" marks list items).
xql_r_cast_code <- "
import pyarrow as pa

def _map(t, int64):
    if (pa.types.is_timestamp(t) or pa.types.is_duration(t)) and t.unit == 'ns':
        kind = 'timestamp' if pa.types.is_timestamp(t) else 'duration'
        if int64:
            return pa.int64(), kind
        return (pa.timestamp('us', t.tz) if kind == 'timestamp' else pa.duration('us')), kind
    if pa.types.is_struct(t):
        fields, kinds = _fields(list(t), int64)
        return pa.struct(fields), kinds
    if pa.types.is_list(t) or pa.types.is_large_list(t):
        value, kind = _map(t.value_type, int64)
        make = pa.list_ if pa.types.is_list(t) else pa.large_list
        return make(t.value_field.with_type(value)), (None if kind is None else {'[]': kind})
    return t, None

def _fields(fields, int64):
    out, kinds = [], {}
    for f in fields:
        t, kind = _map(f.type, int64)
        out.append(f.with_type(t))
        if kind is not None:
            kinds[f.name] = kind
    return out, (kinds or None)

def r_reader(reader, int64):
    source = reader.schema
    fields, kinds = _fields(list(source), int64)
    target = pa.schema(fields, metadata=source.metadata)
    state = {'lost': False}
    if target.equals(source):
        return reader, kinds, state
    def batches():
        for batch in reader:
            if int64:
                yield batch.cast(target)
                continue
            # The unsafe cast raises any real error; once it succeeds, the
            # safe cast can fail only on dropped sub-microsecond parts.
            out = batch.cast(target, safe=False)
            if not state['lost']:
                try:
                    batch.cast(target)
                except pa.ArrowInvalid:
                    state['lost'] = True
            yield out
    return pa.RecordBatchReader.from_batches(target, batches()), kinds, state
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

xql_timestamp_nanotime <- function() {
  mode <- getOption("xql.timestamp", "POSIXct")
  if (!is.character(mode) || length(mode) != 1L || !mode %in% c("POSIXct", "nanotime")) {
    stop('`options(xql.timestamp)` must be "POSIXct" or "nanotime".', call. = FALSE)
  }
  if (mode == "nanotime" && !requireNamespace("nanotime", quietly = TRUE)) {
    stop('`options(xql.timestamp = "nanotime")` requires the nanotime package; ',
         'install it with install.packages("nanotime").', call. = FALSE)
  }
  mode == "nanotime"
}

# Replace the leaves named in `kinds` using `leaf(value, kind)`, walking data
# frame columns for structs and list elements for lists.
xql_map_kinds <- function(x, kinds, leaf) {
  if (is.null(x)) {
    # A missing list element stays missing.
    return(x)
  }
  if (is.character(kinds)) {
    return(leaf(x, kinds))
  }
  if (!is.null(kinds[["[]"]])) {
    return(lapply(x, xql_map_kinds, kinds[["[]"]], leaf))
  }
  for (name in names(kinds)) {
    x[[name]] <- xql_map_kinds(x[[name]], kinds[[name]], leaf)
  }
  x
}

# The prototype nanoarrow converts to, with integer64 at each cast column. A
# list prototype (a vctrs list_of) keeps its element prototype in "ptype".
xql_int64_ptype <- function(ptype, kinds) {
  if (is.character(kinds)) {
    return(bit64::integer64())
  }
  if (!is.null(kinds[["[]"]])) {
    attr(ptype, "ptype") <- xql_int64_ptype(attr(ptype, "ptype"), kinds[["[]"]])
    return(ptype)
  }
  for (name in names(kinds)) {
    ptype[[name]] <- xql_int64_ptype(ptype[[name]], kinds[[name]])
  }
  ptype
}

# R-convertible batches: `convert(x)` turns a batch or the whole stream into a
# data frame, and `lost()` reports whether sub-microsecond precision was
# dropped so far. `use_nanotime` comes from xql_timestamp_nanotime().
xql_r_stream <- function(producer, use_nanotime) {
  pyarrow <- reticulate::import("pyarrow", convert = FALSE)
  reader <- pyarrow$RecordBatchReader$from_stream(producer)
  out <- reticulate::py_get_item(xql_r_cast(), "r_reader")(reader, use_nanotime)
  kinds <- reticulate::py_to_r(reticulate::py_get_item(out, 1L))
  state <- reticulate::py_get_item(out, 2L)
  stream <- xql_export_stream(reticulate::py_get_item(out, 0L))
  ptype <- NULL
  if (use_nanotime && length(kinds)) {
    # Ask nanoarrow for integer64 so the int64 counts convert exactly.
    ptype <- nanoarrow::infer_nanoarrow_ptype(nanoarrow::infer_nanoarrow_schema(stream))
    ptype <- xql_int64_ptype(ptype, kinds)
  }
  convert <- function(x) {
    rows <- if (inherits(x, "nanoarrow_array_stream")) {
      nanoarrow::convert_array_stream(x, to = ptype)
    } else {
      nanoarrow::convert_array(x, to = ptype)
    }
    if (!is.null(ptype)) {
      rows <- xql_map_kinds(rows, kinds, function(x, kind) {
        if (kind == "timestamp") nanotime::nanotime(x) else nanotime::as.nanoduration(x)
      })
    }
    rows
  }
  lost <- function() reticulate::py_to_r(state$get("lost"))
  list(stream = stream, convert = convert, lost = lost)
}

xql_warn_truncated <- function() {
  warning("Sub-microsecond time precision was truncated; set ",
          "`options(xql.timestamp = \"nanotime\")` to keep it.", call. = FALSE)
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
