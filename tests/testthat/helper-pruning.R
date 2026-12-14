with_pruning_fixture <- function(run) {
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
            reads.append(block["x"].start)

    def tracking_reader(*args, **kwargs):
        return original(*args, _iteration_callback=count_value_read, **kwargs)

    def install():
        sql.read_xarray_table = tracking_reader

    def restore():
        sql.read_xarray_table = original

    return dataset, install, restore, reads.clear, lambda: len(reads), reads.copy

dataset, install, restore, reset, count, blocks = pruning_fixture()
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
  run(
    dplyr::tbl(conn, "pruning_grid"),
    list(
      reset = function() invisible(fixture$reset()),
      count = function() reticulate::py_to_r(fixture$count()),
      # The zero-based x start uniquely identifies each chunk on this grid.
      blocks = function() as.integer(reticulate::py_to_r(fixture$blocks()))
    )
  )
}
