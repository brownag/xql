pruning_scan <- function(filtered) {
  fixture <- reticulate::py_run_string(
    r"(
def pruning_fixture():
    import numpy as np
    import xarray as xr
    from xarray_sql import sql

    dataset = xr.Dataset(
        {"value": (("x", "y"), np.arange(24.0).reshape(8, 3))},
        coords={"x": np.arange(8), "y": [10, 20, 30]},
    ).chunk({"x": 2, "y": 3})
    reads = []
    original = sql.read_xarray_table

    def count_value_read(block, names):
        if "value" in names:
            reads.append(block)

    def tracking_reader(*args, **kwargs):
        return original(*args, _iteration_callback=count_value_read, **kwargs)

    def install():
        sql.read_xarray_table = tracking_reader

    def restore():
        sql.read_xarray_table = original

    return dataset, install, restore, reads.clear, lambda: len(reads)

dataset, install, restore, reset, count = pruning_fixture()
)",
    local = TRUE, convert = FALSE
  )
  conn <- xql_connect()
  on.exit(DBI::dbDisconnect(conn))
  fixture$install()
  tryCatch(
    xql_register(conn, "pruning_grid", fixture$dataset),
    finally = fixture$restore()
  )
  query <- dplyr::tbl(conn, "pruning_grid")
  if (filtered) {
    query <- dplyr::filter(query, x < 2L)
  }
  query <- dplyr::select(query, value)
  fixture$reset()
  rows <- dplyr::collect(query)
  list(
    values = sort(rows$value, na.last = TRUE),
    reads = reticulate::py_to_r(fixture$count())
  )
}
