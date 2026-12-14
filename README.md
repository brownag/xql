# xql

`xql` is an experimental R interface to xarray-sql. Build lazy `dplyr` queries
against labeled arrays and materialize the results in R.

## Setup

Install the R package from this checkout with `R CMD INSTALL .`. The example
uses the optional R packages `dplyr`, `arrow`, `nanoarrow`, `sf`, and `stars`.

Prepare a Python environment separately and set `RETICULATE_PYTHON` to the
absolute path to its `bin/python` before starting R. The tested environment used
Python 3.12.12, xarray-sql 0.8.0, xarray 2025.7.0, DataFusion 55.0.0, PyArrow
26.0.1, NumPy 2.3.1, pandas 2.3.0, and netCDF4 1.7.2. Loading `xql` does not
initialize Python; connecting does.

## Query a local NetCDF file

In a fresh R session, create a temporary fixture and query it:

```r
library(xql)
library(dplyr)

path <- tempfile(fileext = ".nc")
dataset <- reticulate::py_eval(
  "__import__('xarray').Dataset({'v': (('y', 'x'), [[11, 12, 13], [21, 22, 23]])}, coords={'y': [10, 20], 'x': [100, 120, 140]})",
  convert = FALSE
)
dataset$to_netcdf(path, engine = "netcdf4")

conn <- xql_connect()
query <- xql_open(conn, path, name = "grid") |>
  filter(x >= 120) |>
  arrange(y, x) |>
  select(y, x, v)

collect(query)
arrow::as_arrow_table(query)
stream <- nanoarrow::as_nanoarrow_array_stream(query)
arrow::as_arrow_table(stream)  # consume the stream
xql_as_stars(query)

DBI::dbDisconnect(conn)
unlink(path)
```

Keep the connection and file available while querying. NetCDF data variables
must share the same ordered dimension tuple. Arrow and nanoarrow use the query
schema by default; pass `schema` to request a compatible cast. Passing an
explicit nanoarrow schema requires the R `arrow` package. If the schema differs
from the query schema, the result is materialized before returning a new stream.

`xql_as_stars()` supports one numeric variable on a rectilinear grid with
finite numeric dimension coordinates. It preserves axis order and cell centers,
rejects curvilinear grids, and does not infer a CRS or preserve general CF
metadata.

With the connection still open, use `xql_filter_spatial()` to mask a grid
with a polygon in the grid's native XY coordinates:

```r
polygon <- sf::st_as_sfc("POLYGON ((120 10, 140 10, 120 20, 120 10))")
xql_filter_spatial(query, "x", "y", polygon)
```

SQL first restricts the query to the polygon's bounding box. The bounded
grid is then materialized as `stars` and `sf` tests cell centers in R using
planar geometry. The mask includes boundary centers, including those on hole
boundaries, and preserves the bounded axes and existing missing values. The
function errors if the bounding box selects no cell centers. It does not
reproject geometry or handle polygons crossing a coordinate seam. Engine-side
polygon masking is a follow-up because the pinned engine lacks the spatial
predicates.

Package tests run offline by default. To enable the Python integration tests
from the checkout, set `XQL_RUN_PYTHON_TESTS=true` and `RETICULATE_PYTHON`, then run
`Rscript --vanilla -e 'devtools::test(stop_on_failure = TRUE)'`.
