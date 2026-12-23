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

# POSIXct cannot hold nanoseconds: it counts seconds in a double. For R output,
# PyArrow casts nanosecond timestamps, nested ones included, to microseconds and
# records whether that dropped anything, so the caller can warn. Nanosecond
# durations become seconds in a double: nanoarrow would warn about long ones,
# even whole days. For nanotime output, both become int64 counts instead.
#
# `kinds` mirrors the columns: "timestamp", "duration" or "seconds" where R has
# to restore a class, a tuple by field position for a struct, a dict for list
# items, or None.
xql_r_cast_code <- "
import pyarrow as pa
import pyarrow.compute as pc

def _is_list(t):
    return pa.types.is_list(t) or pa.types.is_large_list(t)

def _plain(t):
    # Maps and fixed-size lists reach R as lists, and nulls as logical NA. PyArrow
    # corrupts a nested null type that it casts to itself, so none may remain.
    if pa.types.is_null(t):
        return pa.bool_()
    if pa.types.is_map(t):
        t = pa.list_(pa.struct([t.key_field, t.item_field]))
    if pa.types.is_fixed_size_list(t):
        t = pa.list_(t.value_field)
    if pa.types.is_struct(t):
        return pa.struct([f.with_type(_plain(f.type)) for f in t])
    if _is_list(t):
        make = pa.list_ if pa.types.is_list(t) else pa.large_list
        return make(t.value_field.with_type(_plain(t.value_type)))
    return t

def _map(t, int64):
    if pa.types.is_timestamp(t) and t.unit == 'ns':
        return (pa.int64(), 'timestamp') if int64 else (pa.timestamp('us', t.tz), None)
    if pa.types.is_duration(t) and t.unit == 'ns':
        return (pa.int64(), 'duration') if int64 else (pa.float64(), 'seconds')
    if pa.types.is_struct(t):
        fields, kinds = _fields(list(t), int64)
        # _rebuild() can put nulls in any field.
        return pa.struct([f.with_nullable(True) for f in fields]), kinds
    if _is_list(t):
        value, kind = _map(t.value_type, int64)
        make = pa.list_ if pa.types.is_list(t) else pa.large_list
        return make(t.value_field.with_type(value)), (None if kind is None else {'item': kind})
    return t, None

def _fields(fields, int64):
    mapped = [_map(f.type, int64) for f in fields]
    kinds = tuple(kind for _, kind in mapped)
    return ([f.with_type(t) for f, (t, _) in zip(fields, mapped)],
            None if all(kind is None for kind in kinds) else kinds)

def _rebuild(array, int64):
    # A data frame column cannot be null itself, and nanoarrow would show the
    # values stored under a null struct, so make its fields null instead. This
    # also drops values stored under null lists.
    t = array.type
    if pa.types.is_struct(t) and t.num_fields:
        children = [_rebuild(child, int64) for child in array.flatten()]
        fields = [f.with_type(c.type).with_nullable(True) for f, c in zip(t, children)]
        return pa.StructArray.from_arrays(children, fields=fields, mask=array.is_null())
    if not int64 and pa.types.is_duration(t) and t.unit == 'ns':
        return pc.divide(array.cast(pa.int64()).cast(pa.float64(), safe=False), 1e9)
    if not _is_list(t):
        return array
    values = _rebuild(array.flatten(), int64)
    large = pa.types.is_large_list(t)
    offset = pa.int64() if large else pa.int32()
    sizes = pc.fill_null(pc.list_value_length(array), 0)
    offsets = pa.concat_arrays([pa.array([0], offset), pc.cumulative_sum(sizes).cast(offset)])
    item = t.value_field.with_type(values.type)
    return (pa.LargeListArray if large else pa.ListArray).from_arrays(
        offsets, values, type=pa.large_list(item) if large else pa.list_(item),
        mask=array.is_null())

def r_reader(reader, int64):
    source = reader.schema
    plain = [f.with_type(_plain(f.type)) for f in source]
    fields, kinds = _fields(plain, int64)
    target = pa.schema(fields, metadata=source.metadata)
    state = {'truncated': False}
    if target.equals(source) and not any(pa.types.is_nested(f.type) for f in source):
        return reader, kinds, state
    def batches():
        for batch in reader:
            columns = [
                _rebuild(c if c.type.equals(f.type) else c.cast(f.type), int64)
                for c, f in zip(batch.columns, plain)
            ]
            # Without hidden values, a safe cast that fails where the unsafe one
            # succeeds can only have dropped sub-microsecond parts.
            try:
                columns = [c.cast(f.type) for c, f in zip(columns, target)]
            except pa.ArrowInvalid:
                columns = [c.cast(f.type, safe=False) for c, f in zip(columns, target)]
                state['truncated'] = True
            yield pa.RecordBatch.from_arrays(columns, schema=target)
    return pa.RecordBatchReader.from_batches(target, batches()), kinds, state
"

xql_r_reader <- function(reader, use_nanotime) {
  builtins <- reticulate::import_builtins(convert = FALSE)
  namespace <- reticulate::dict(convert = FALSE)
  builtins$exec(xql_r_cast_code, namespace)
  reticulate::py_get_item(namespace, "r_reader")(reader, use_nanotime)
}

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

# Restore the classes marked in `kinds`, walking data frame columns for structs
# and list elements for lists.
xql_restore_times <- function(x, kinds) {
  if (is.null(x)) {
    # A missing list element stays missing.
    return(x)
  }
  if (is.character(kinds)) {
    return(switch(kinds,
      timestamp = nanotime::nanotime(x),
      duration = nanotime::as.nanoduration(x),
      seconds = as.difftime(x, units = "secs")
    ))
  }
  if (!is.null(names(kinds))) {
    return(lapply(x, xql_restore_times, kinds$item))
  }
  for (i in which(!vapply(kinds, is.null, NA))) {
    x[[i]] <- xql_restore_times(x[[i]], kinds[[i]])
  }
  x
}

# The prototype nanoarrow converts to, with integer64 at each cast column. A
# list prototype (a vctrs list_of) keeps its element prototype in "ptype".
xql_int64_ptype <- function(ptype, kinds) {
  if (is.character(kinds)) {
    return(bit64::integer64())
  }
  if (!is.null(names(kinds))) {
    attr(ptype, "ptype") <- xql_int64_ptype(attr(ptype, "ptype"), kinds$item)
    return(ptype)
  }
  for (i in which(!vapply(kinds, is.null, NA))) {
    ptype[[i]] <- xql_int64_ptype(ptype[[i]], kinds[[i]])
  }
  ptype
}

# R-convertible batches: `convert(x)` turns a batch or the whole stream into a
# data frame, and `truncated()` reports whether sub-microsecond precision was
# dropped so far. `use_nanotime` comes from xql_timestamp_nanotime().
xql_r_stream <- function(producer, use_nanotime) {
  pyarrow <- reticulate::import("pyarrow", convert = FALSE)
  reader <- pyarrow$RecordBatchReader$from_stream(producer)
  out <- xql_r_reader(reader, use_nanotime)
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
    if (length(kinds)) xql_restore_times(rows, kinds) else rows
  }
  truncated <- function() reticulate::py_to_r(state$get("truncated"))
  list(stream = stream, convert = convert, truncated = truncated)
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
