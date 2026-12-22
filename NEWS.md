# xql 0.1.0

Initial release.

- Lazy DBI/`dbplyr` queries over NetCDF files, local Zarr stores, and
  `xarray.Dataset` objects via `xarray-sql` (DataFusion). `xql_open()` opens
  NetCDF files and local Zarr store directories.
- `xql_dataset()` and `as_xql_dataset()` coercion for `list`, `data.frame`,
  `matrix`, `array`, and `stars` inputs.
- Bounded zero-copy Arrow streaming with `nanoarrow`/`arrow` in the native
  result schema (requesting a different schema reads the full result before
  casting) and incremental result retrieval with `dbFetch()`.
- Rectilinear `stars` grid materialization preserving exact cell centers and
  CF metadata: variable `units`, `datetime64` and standard-calendar `cftime`
  time axes, and the CRS from a `grid_mapping` variable. Files with a CF
  `grid_mapping` variable open with `xql_open()`.
- Native-coordinate bbox, longitude-seam, and planar polygon spatial filtering
  with `xql_filter_bbox()`, `xql_filter_longitude_bbox()`, and
  `xql_filter_spatial()`.
- Query-plan inspection with `xql_explain()`.
- A vignette, `vignette("xql")`, walks from a NetCDF file through `dplyr` to
  Arrow and `stars`.
- Dual-stack Python CI verification.
