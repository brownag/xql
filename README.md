xql
================

[![check](https://github.com/brownag/xql/actions/workflows/check.yaml/badge.svg)](https://github.com/brownag/xql/actions/workflows/check.yaml)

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
> on Linux with Python 3.12 and 3.15.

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

`py_require()` needs reticulate 1.41.0 or later, which `pak` installs
with `xql`.

`xql` uses [reticulate](https://rstudio.github.io/reticulate/) to run
Python. Declare the Python packages it needs at the start of each
session, before connecting:

``` r
reticulate::py_require(
  c("xarray-sql==0.8.0", "netCDF4", "dask", "zarr"),
  python_version = "3.12"
)
```

reticulate then creates and caches a matching environment with
[uv](https://docs.astral.sh/uv/). The first call takes a minute or two;
later sessions reuse the cache. To make it permanent, put the call in
your `.Rprofile`.

For other setups, such as an existing virtual environment or conda, see
reticulate’s guides to [Python version
configuration](https://rstudio.github.io/reticulate/articles/versions.html)
and [installing Python
packages](https://rstudio.github.io/reticulate/articles/python_packages.html).

### 3. Check that it works

``` r
library(xql)
conn <- xql_connect()
all(vapply(c("xarray_sql", "netCDF4", "dask", "zarr"), reticulate::py_module_available, NA))
#> [1] TRUE
```

This should print `TRUE`. If it prints `FALSE`, reticulate chose another
Python; see [Troubleshooting](#troubleshooting).

Loading `xql` does not start Python; `xql_connect()` does. The quick
start below reuses this connection.

## Quick start

This example creates a small in-memory dataset and queries it:

``` r
library(dplyr)

# A 2 x 3 grid with dimensions y and x and one variable, v
ds <- xql_dataset(
  v = matrix(c(11L, 12L, 13L, 21L, 22L, 23L), nrow = 2, byrow = TRUE),
  coords = list(y = c(10L, 20L), x = c(100L, 120L, 140L))
)

xql_register(conn, "grid", ds)
grid <- tbl(conn, "grid")

query <- grid |>
  filter(x >= 120L) |>
  arrange(y, x)

collect(query)
#> # A tibble: 4 × 3
#>       y     x     v
#>   <dbl> <dbl> <int>
#> 1    10   120    12
#> 2    10   140    13
#> 3    20   120    22
#> 4    20   140    23
```

`tbl(conn, "grid")` returns a lazy `dplyr` table. Nothing is read until
you call `collect()` or another function that materializes results. Keep
the connection open while you query it; the examples below reuse `conn`,
`grid`, and `query`.

> **Tip:** compare integer coordinates with integer literals, as in
> `x >= 120L`. With `x >= 120`, the engine converts the column to a
> double before comparing, which stops it from skipping chunks.
> `xql_filter_bbox()` handles this for you.

## Usage

### Open data

- **NetCDF files or local Zarr stores:**
  `xql_open(conn, path, name = NULL)`. A directory path opens as a Zarr
  store. All data variables must share the same ordered dimensions.
  Coordinate filters on Zarr stores skip chunks outside the filter.
- **R arrays, matrices, data frames, or `stars` grids:** build a dataset
  with `xql_dataset()` or `as_xql_dataset()`, then register it with
  `xql_register(conn, name, dataset, chunks = NULL)` and query it via
  `dplyr::tbl(conn, name)`.
- **xarray Datasets** already in Python, such as remote data opened with
  xarray: `xql_register(conn, name, dataset, chunks = NULL)`, then
  `dplyr::tbl(conn, name)`.

### Query with dplyr or SQL

The connection is a DBI connection, so `dplyr` verbs and plain SQL both
work:

``` r
grid |>
  group_by(y) |>
  summarise(mean_v = mean(v, na.rm = TRUE)) |>
  collect()
#> # A tibble: 2 × 2
#>       y mean_v
#>   <dbl>  <dbl>
#> 1    10     12
#> 2    20     22

DBI::dbGetQuery(conn, "SELECT y, AVG(v) AS mean_v FROM grid GROUP BY y")
#>    y mean_v
#> 1 10     12
#> 2 20     22
```

`DBI::dbSendQuery()` with `DBI::dbFetch(res, n)` reads large results in
batches. For queries that can stream, such as filters and projections
without an `ORDER BY` or aggregate, the first batches may read only the
chunks they need; fetching also reads one batch ahead.
`DBI::dbListTables()` lists registered tables, and
`DBI::dbExistsTable()` checks whether one exists. A name such as
`"multi.i"` cannot tell a dotted table name in the default schema from
table `i` in schema `multi`; use
`DBI::Id(schema = "multi", table = "i")` to be exact.

### Get results in other forms

| Function                                      | Returns                  |
|-----------------------------------------------|--------------------------|
| `collect(query)`                              | a data frame             |
| `arrow::as_arrow_table(query)`                | an Arrow table           |
| `nanoarrow::as_nanoarrow_array_stream(query)` | a streaming Arrow reader |
| `xql_as_stars(query)`                         | a `stars` grid           |

R data frames hold times as doubles, so nanosecond timestamps arrive at
microsecond precision, with a warning if that drops data. Before 1697
and after 2242, doubles are about two microseconds apart, so times are
rounded further without a warning. Set
`options(xql.timestamp = "nanotime")` to get exact `nanotime` timestamps
and `nanoduration` durations; this needs the `nanotime` package. The
option is read when a query is sent. Dictionary-encoded columns ignore
it: they always arrive as `POSIXct` or `difftime`, and truncated
timestamps in them do not warn. Arrow outputs always keep nanoseconds.

`xql_as_stars()` supports one numeric variable on a regular
(rectilinear) grid. It keeps the axis order and cell centers, the
variable’s `units`, time axes as `POSIXct`, the coordinate reference
system (CRS) from a CF `grid_mapping` variable, and coordinate `units`
on dimensions other than x and y, such as depth in `cm`. In `stars`, x
and y take their units from the CRS. See `vignette("xql")` for an
end-to-end example.

### Filter by location

These filters work in the data’s own coordinates. They do not reproject
anything.

``` r
# Rectangle: x between 110 and 140, y between 10 and 20
xql_filter_bbox(query, "x", "y", xlim = c(110, 140), ylim = c(10, 20))
#> # A query:    ?? x 3
#> # Database:   xql_connection
#> # Ordered by: y, x
#>       y     x     v
#>   <dbl> <dbl> <int>
#> 1    10   120    12
#> 2    10   140    13
#> 3    20   120    22
#> 4    20   140    23

# Longitude range that crosses the seam of a 0-360 grid
lonlat <- xql_dataset(
  t = matrix(1:4, nrow = 1),
  coords = list(lat = 0L, lon = c(0L, 5L, 180L, 355L))
)
xql_register(conn, "lonlat", lonlat)
tbl(conn, "lonlat") |>
  xql_filter_longitude_bbox("lon", "lat",
    lonlim = c(350, 10), latlim = c(-10, 10), domain = c(0, 360)
  ) |>
  collect()
#> # A tibble: 3 × 3
#>     lat   lon     t
#>   <dbl> <dbl> <int>
#> 1     0     0     1
#> 2     0     5     2
#> 3     0   355     4

# Polygon mask (needs sf and stars)
polygon <- sf::st_as_sfc("POLYGON ((120 10, 140 10, 120 20, 120 10))")
xql_filter_spatial(query, "x", "y", polygon)
#> stars object with 2 dimensions and 1 attribute
#> attribute(s):
#>    Min. 1st Qu. Median     Mean 3rd Qu. Max. NAs
#> v    12    12.5     13 15.66667    17.5   22   1
#> dimension(s):
#>   from to offset delta point x/y
#> y    1  2      5    10 FALSE [y]
#> x    1  2    110    20 FALSE [x]
```

- `xql_filter_bbox()` keeps cells inside a rectangle. It runs in the
  query engine, so chunks outside the box are never read.
- `xql_filter_longitude_bbox()` handles a longitude interval whose lower
  bound is greater than its upper bound, such as 350 to 10 on a 0 to 360
  grid. It selects both sides of the seam.
- `xql_filter_spatial()` first narrows the query to the polygon’s
  bounding box in the engine, then keeps the cells whose centers fall
  inside the polygon (boundaries included) and returns a `stars` grid.
  It does not reproject: a polygon whose CRS differs from the grid’s is
  an error. It does not handle polygons that cross a coordinate seam.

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

When you are done, close the connection:

``` r
DBI::dbDisconnect(conn)
#> [1] TRUE
```

## Limitations

- Experimental and tested only on Linux with Python 3.12 and 3.15.
- Curvilinear grids are unsupported. `xql_as_stars()` converts only
  standard-calendar time axes; other `cftime` calendars, such as
  `noleap`, are rejected.
- Polygon masks run in R after a bounding-box query. The engine does not
  yet support polygon predicates.
- Spatial filters use native coordinates only, with no reprojection.

## Troubleshooting

- **`ModuleNotFoundError: No module named 'xarray_sql'`** or a warning
  that `py_require()` packages are not installed: reticulate chose
  another Python, such as an existing `~/.virtualenvs/r-reticulate`. Run
  `reticulate::py_config()` to see which one. Set
  `RETICULATE_PYTHON=managed` before starting R so `py_require()` is
  used, and restart R if Python has already started. See reticulate’s
  [order of
  discovery](https://rstudio.github.io/reticulate/articles/versions.html#order-of-discovery).

## Contributing

See [CONTRIBUTING.md](.github/CONTRIBUTING.md) for the development
setup, tests, and checks.
