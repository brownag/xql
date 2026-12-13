# Run with RETICULATE_PYTHON pointing to a prepared Python environment.
reticulate::py_run_string(r"--(
import sys
from importlib.metadata import version

import numpy as np
import pyarrow as pa
import xarray as xr
import xarray_sql as xql

print(f"Python: {sys.executable} ({sys.version.split()[0]})")
print(f"xarray_sql import: {xql.__file__}")
for name in ("xarray-sql", "xarray", "datafusion", "pyarrow", "numpy"):
    print(f"{name}: {version(name)}")

engines = xr.backends.list_engines()
for backend in ("netcdf4", "h5netcdf", "scipy"):
    print(f"NetCDF backend {backend}: {'available' if backend in engines else 'missing'}")

dataset = xr.Dataset(
    {"v": ("i", np.array([2, 4, 6], dtype="int64"))},
    coords={"i": [0, 1, 2]},
)
ctx = xql.Context()
ctx.from_dataset("toy", dataset)
result = ctx.sql("SELECT v FROM toy WHERE i = 1")

print(f"Query result: {type(result).__module__}.{type(result).__name__}")
for name in ("schema", "to_arrow_table", "to_arrow_reader", "execute_stream",
             "__arrow_c_stream__", "to_dataset"):
    print(f"Result API {name}: {'available' if hasattr(result, name) else 'missing'}")

table = result.to_arrow_table()
expected_schema = pa.schema([("v", pa.int64())])
if not table.schema.equals(expected_schema):
    raise AssertionError(f"Expected schema {expected_schema}; got {table.schema}")

values = table["v"].to_pylist()
if values != [4]:
    raise AssertionError(f"Expected [4]; got {values}")

print(f"Smoke query passed: {table.schema}; values = {values}")
)--")
