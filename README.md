xql
================

`xql` lets you query labeled multidimensional arrays (NetCDF files and
[xarray](https://xarray.dev) Datasets) from R with `dplyr` verbs or SQL.
It is an R interface to the Python package
[xarray-sql](https://github.com/xqlsystems/xarray-sql), which runs
queries with the [Apache DataFusion](https://datafusion.apache.org)
engine.

Each grid cell becomes a table row: one column per dimension coordinate
and one per data variable. Queries stay lazy until you collect them, and
filters on coordinates can skip chunks of the source data that cannot
match, so you read only the part of a large array that you need.

> **Status:** experimental. The interface may change, and it is tested
> on Linux with Python 3.12.

## Installation

`xql` needs both an R package and a Python environment.

### 1. Install the R package

``` r
# install.packages("pak")
pak::pak("brownag/xql")

# dplyr is recommended for building queries
install.packages("dplyr")
```

Optional packages enable more features: `arrow` (Arrow tables), `stars`
(gridded output), and `sf` (polygon masks).

### 2. Set up Python

The simplest route lets
[reticulate](https://rstudio.github.io/reticulate/) create and manage
the Python environment for you, using [uv](https://docs.astral.sh/uv/).
Run this at the start of each session, before connecting:

``` r
reticulate::py_require(
  c("xarray-sql==0.8.0", "netCDF4", "dask"),
  python_version = "3.12"
)
```

The first call downloads Python and the packages, which takes a minute
or two. Later sessions reuse the cache. To make it permanent, put the
call in your `~/.Rprofile` or the project’s `.Rprofile`.

If reticulate picks up a different Python instead (for example an
existing `~/.virtualenvs/r-reticulate`), start R with
`RETICULATE_PYTHON=managed` set, or see the alternative below.

#### Alternative: a pinned virtual environment

To reproduce the exact tested versions, build a virtual environment from
[`requirements-python.txt`](requirements-python.txt) and point
reticulate at it:

``` sh
req=$(mktemp)
curl -fsSL -o "$req" https://raw.githubusercontent.com/brownag/xql/main/requirements-python.txt
python3.12 -m venv ~/.venvs/xql
~/.venvs/xql/bin/python -m pip install -r "$req"
```

Then, in the shell before starting R:

``` sh
export RETICULATE_PYTHON=~/.venvs/xql/bin/python
```

Or add `RETICULATE_PYTHON=~/.venvs/xql/bin/python` to the project’s
`.Renviron` if it has one, or to `~/.Renviron` otherwise. R reads only
the first of these that exists.

Use a real `python3.12` binary, not a shim such as pyenv’s or uv’s, so
the environment’s interpreter path stays valid.

### 3. Check that it works

``` r
library(xql)
conn <- xql_connect()
reticulate::py_config()  # shows which Python is in use
DBI::dbDisconnect(conn)
```

Loading `xql` does not start Python; `xql_connect()` does. If it fails,
see [Troubleshooting](#troubleshooting).

## Quick start

This example writes a small NetCDF file and queries it:

``` r
library(xql)
library(dplyr)

# A 2 x 3 grid with dimensions y and x and one variable, v
path <- tempfile(fileext = ".nc")
dataset <- reticulate::py_eval(
  "__import__('xarray').Dataset(
     {'v': (('y', 'x'), [[11, 12, 13], [21, 22, 23]])},
     coords={'y': [10, 20], 'x': [100, 120, 140]})",
  convert = FALSE
)
dataset$to_netcdf(path, engine = "netcdf4")

conn <- xql_connect()
grid <- xql_open(conn, path, name = "grid")

query <- grid |>
  filter(x >= 120L) |>
  arrange(y, x)

collect(query)
#>   y   x  v
#> 1 10 120 12
#> 2 10 140 13
#> 3 20 120 22
#> 4 20 140 23
```

`xql_open()` returns a lazy `dplyr` table. Nothing is read until you
call `collect()` or another function that materializes results. Keep the
connection open and the file in place while you query it. The examples
below reuse `conn` and `grid`; when you are done, run
`DBI::dbDisconnect(conn)` and `unlink(path)`.

> **Tip:** compare integer coordinates with integer literals, as in
> `x >= 120L`. With `x >= 120`, the engine converts the column to a
> double before comparing, which stops it from skipping chunks.
> `xql_filter_bbox()` handles this for you.

## Usage

### Open data

- **NetCDF files:** `xql_open(conn, path, name = NULL)`. All data
  variables must share the same ordered dimensions.
- **xarray Datasets** already in Python, such as Zarr stores or remote
  data opened with xarray: `xql_register(conn, name, dataset)`, then
  `dplyr::tbl(conn, name)`.

### Query with dplyr or SQL

The connection is a DBI connection, so `dplyr` verbs and plain SQL both
work:

``` r
grid |>
  group_by(y) |>
  summarise(mean_v = mean(v, na.rm = TRUE)) |>
  collect()

DBI::dbGetQuery(conn, "SELECT y, AVG(v) AS mean_v FROM grid GROUP BY y")
```

`DBI::dbSendQuery()` with `DBI::dbFetch(res, n)` reads large results in
batches. For queries that can stream, such as filters and projections
without an `ORDER BY` or aggregate, the first batches may read only the
chunks they need; fetching also reads one batch ahead.

### Get results in other forms

| Function                                      | Returns                  |
|-----------------------------------------------|--------------------------|
| `collect(query)`                              | a data frame             |
| `arrow::as_arrow_table(query)`                | an Arrow table           |
| `nanoarrow::as_nanoarrow_array_stream(query)` | a streaming Arrow reader |
| `xql_as_stars(query)`                         | a `stars` grid           |

`xql_as_stars()` supports one numeric variable on a regular
(rectilinear) grid. It keeps the axis order and cell centers, but does
not set a coordinate reference system (CRS) or keep general CF metadata.

### Filter by location

These filters work in the data’s own coordinates. They do not reproject
anything.

``` r
# Rectangle: x between 110 and 140, y between 10 and 20
xql_filter_bbox(query, "x", "y", xlim = c(110, 140), ylim = c(10, 20))

# Longitude range that crosses the seam of a 0-360 grid.
# `global` stands for a table with lon and lat columns, such as a
# global climate grid opened with xql_open().
xql_filter_longitude_bbox(global, "lon", "lat",
  lonlim = c(350, 10), latlim = c(-10, 10), domain = c(0, 360)
)

# Polygon mask (needs sf and stars)
polygon <- sf::st_as_sfc("POLYGON ((120 10, 140 10, 120 20, 120 10))")
xql_filter_spatial(query, "x", "y", polygon)
```

- `xql_filter_bbox()` keeps cells inside a rectangle. It runs in the
  query engine, so chunks outside the box are never read.
- `xql_filter_longitude_bbox()` handles a longitude interval whose lower
  bound is greater than its upper bound, such as 350 to 10 on a 0 to 360
  grid. It selects both sides of the seam.
- `xql_filter_spatial()` first narrows the query to the polygon’s
  bounding box in the engine, then keeps the cells whose centers fall
  inside the polygon (boundaries included) and returns a `stars` grid.
  It does not handle polygons that cross a coordinate seam.

### Inspect a query

`xql_explain(query)` returns the logical and physical DataFusion plans
as a data frame. A filter listed under `partial_filters` on the
`TableScan` is applied while reading, so chunks that cannot match are
skipped:

``` r
cat(xql_explain(query)$plan[1])
#> Sort: grid.y ASC NULLS LAST, grid.x ASC NULLS LAST
#>   Filter: grid.x >= Int64(120)
#>     TableScan: grid projection=[y, x, v], partial_filters=[grid.x >= Int64(120)]
```

## Limitations

- Experimental and tested only on Linux with Python 3.12.
- Curvilinear grids and CF metadata (for example CRS or units) are not
  carried into R results.
- Polygon masks run in R after a bounding-box query. The engine does not
  yet support polygon predicates.
- Spatial filters use native coordinates only, with no reprojection.

## Troubleshooting

- **`ModuleNotFoundError: No module named 'xarray_sql'`**: reticulate is
  using a Python without xarray-sql. Run `reticulate::py_config()` to
  see which one. Call `py_require()` before anything starts Python, or
  set `RETICULATE_PYTHON` before R starts. Once Python has started in an
  R session, restart R to switch.
- **Errors opening NetCDF files**: install `netCDF4` in the Python
  environment (it is included in both setups above).
- **A different Python is used despite `py_require()`**: an existing
  environment, such as `~/.virtualenvs/r-reticulate`, may take
  precedence. Set `RETICULATE_PYTHON=managed` before starting R.

## Contributing

See [CONTRIBUTING.md](.github/CONTRIBUTING.md) for the development
setup, tests, and checks.
