xql
================

`xql` is an experimental R interface to xarray-sql. Build lazy `dplyr`
queries against labeled arrays and materialize the results in R.

## Setup

R prerequisites: `DBI`, `dbplyr`, `methods`, and `reticulate` are
required. The examples and tests also use `dplyr`, `arrow`, `nanoarrow`,
`sf`, `stars`, `testthat`, and `devtools`.

Create the Python environment from the package root with CPython 3.12
(use a real `python3.12` binary, not a shim) and the pinned
requirements. Installing `xarray-sql` from PyPI uses a prebuilt wheel,
so no Rust toolchain is needed on Linux x86_64:

``` sh
python3.12 -m venv /abs/path/xql-venv
/abs/path/xql-venv/bin/python -m pip install --upgrade pip
/abs/path/xql-venv/bin/python -m pip install -r requirements-python.txt
```

The pins are the tested set: Python 3.12.12, xarray-sql 0.8.0,
DataFusion 55.0.0, PyArrow 26.0.1, xarray 2026.12.0, NumPy 2.5.5, pandas
3.1.2, netCDF4 1.7.5.1.post1, and Dask 2026.11.0. The previous set
(pandas 2.3.0, xarray 2025.7.0, NumPy 2.3.1, Dask 2025.5.1, and netCDF4
1.7.2, with the same xarray-sql, DataFusion, and PyArrow versions) is
also verified.

Install the R package into a library and point reticulate at the
interpreter with an absolute path before starting R:

``` sh
mkdir -p /abs/path/xql-rlib
R CMD INSTALL --library=/abs/path/xql-rlib .
export RETICULATE_PYTHON=/abs/path/xql-venv/bin/python
export R_LIBS=/abs/path/xql-rlib
Rscript --vanilla tools/smoke-xarray-sql.R
```

The smoke script prints the interpreter and the `xarray_sql` import
path; it exits non-zero on failure. Loading `xql` does not initialize
Python; connecting does.

## Query a local NetCDF file

In a fresh R session, create a temporary fixture and query it:

``` r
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

Keep the connection and file available while querying. NetCDF data
variables must share the same ordered dimension tuple. Arrow and
nanoarrow use the query schema by default; pass `schema` to request a
compatible cast. Passing an explicit nanoarrow schema requires the R
`arrow` package. If the schema differs from the query schema, the result
is materialized before returning a new stream.

`xql_as_stars()` supports one numeric variable on a rectilinear grid
with finite numeric dimension coordinates. It preserves axis order and
cell centers, rejects curvilinear grids, and does not infer a CRS or
preserve general CF metadata.

With the connection still open, use `xql_filter_spatial()` to mask a
grid with a polygon in the grid’s native XY coordinates:

``` r
polygon <- sf::st_as_sfc("POLYGON ((120 10, 140 10, 120 20, 120 10))")
xql_filter_spatial(query, "x", "y", polygon)
```

SQL first restricts the query to the polygon’s bounding box. The bounded
grid is then materialized as `stars` and `sf` tests cell centers in R
using planar geometry. The mask includes boundary centers, including
those on hole boundaries, and preserves the bounded axes and existing
missing values. The function errors if the bounding box selects no cell
centers. It does not reproject geometry or handle polygons crossing a
coordinate seam. Engine-side polygon masking is a follow-up because the
pinned engine lacks the spatial predicates.

To filter by a longitude interval that crosses a seam, give an explicit
native domain. A lower bound above the upper bound wraps, selecting
`[lower, domain max]` and `[domain min, upper]` inclusively, without
normalizing or reprojecting coordinates:

``` r
xql_filter_longitude_bbox(query, "x", "y", c(130, 110), c(10, 20), c(100, 140))
```

Package tests run offline by default. To run the Python integration
tests, use the environment above from the package root:

``` sh
XQL_RUN_PYTHON_TESTS=true Rscript --vanilla -e 'devtools::test(stop_on_failure = TRUE)'
```

## Checking

`tools/check.sh` runs the offline tests, the live tests, and a live `R CMD
check` of the built package against one Python environment. Set `XQL_PYTHON`
to its interpreter. CI runs it once per environment: `requirements-python.txt`
(current) and `ci/requirements-python-previous.txt` (previous). It fails on any
test failure, live skip, or check status other than OK.
