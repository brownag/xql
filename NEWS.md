# xql 0.1.0

Initial release.

- Lazy DBI/`dbplyr` queries over NetCDF files, local Zarr stores, and
  `xarray.Dataset` objects via `xarray-sql` (DataFusion). `xql_open()` opens
  NetCDF files and local Zarr store directories.
- `xql_dataset()` and `as_xql_dataset()` coercion for `list`, `data.frame`,
  `matrix`, `array`, and `stars` inputs.
- Bounded zero-copy Arrow streaming with `nanoarrow`/`arrow` in the native
  result schema (requesting a different schema reads the full result before
  casting) and incremental result retrieval with `dbFetch()`. Nanosecond
  timestamps, including those nested in structs, lists, and maps, convert to
  `POSIXct` at microsecond precision, with a warning only when sub-microsecond
  data is truncated; durations convert to `difftime`. Before 1697 and after 2242,
  `POSIXct` rounds to about two microseconds without a warning.
  `options(xql.timestamp = "nanotime")`, read when a query is sent, returns
  exact `nanotime` and `nanoduration` values instead. Dictionary-encoded columns
  ignore the option, and truncated timestamps in them do not warn. The fields of
  a null struct are missing values. After a query fails partway or a fetch is
  interrupted, a fetch that needs more rows fails too rather than return a
  partial result as complete.
- DBI metadata methods: `dbListTables()`, `dbExistsTable()`, `dbGetInfo()`,
  `dbGetStatement()`, `dbGetRowCount()`, and `dbColumnInfo()`.
  They error on a cleared result. `dbDisconnect()` releases results left open.
- Rectilinear `stars` grid materialization preserving exact cell centers and
  CF metadata: variable `units`, coordinate `units` on non-spatial
  dimensions such as depth, `datetime64` and standard-calendar `cftime` time
  axes, and the CRS from a `grid_mapping` variable. Files with a CF
  `grid_mapping` variable open with `xql_open()`. `as_xql_dataset()` on a
  `stars` object writes units back as CF attributes and the CRS as a global
  `crs_wkt` attribute (not a CF `grid_mapping` variable).
- Native-coordinate bbox, longitude-seam, and planar polygon spatial filtering
  with `xql_filter_bbox()`, `xql_filter_longitude_bbox()`, and
  `xql_filter_spatial()`. `xql_filter_spatial()` rejects a polygon whose CRS
  differs from the grid's before reading any cells.
- Query-plan inspection with `xql_explain()`.
- A vignette, `vignette("xql")`, walks from a NetCDF file through `dplyr` to
  Arrow and `stars`.
- Dual-stack Python CI verification.
