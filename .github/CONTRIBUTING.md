# Contributing to xql

Agent and repository conventions are in [AGENTS.md](../AGENTS.md).

## Development setup

Build a Python environment from the uv lockfile with a real CPython binary
(not a pyenv shim or a uv-managed Python). `xarray-sql` installs from a
prebuilt wheel, so no Rust toolchain is needed on Linux x86_64.

```sh
UV_PROJECT_ENVIRONMENT=/abs/path/xql-venv \
  uv sync --locked --python /usr/bin/python3.15 --no-python-downloads
```

The root `pyproject.toml` and `uv.lock` pin the current tested set on
CPython 3.15. `ci/previous/` holds the previous set on CPython 3.12, which CI
also checks; sync it into a separate environment with:

```sh
UV_PROJECT_ENVIRONMENT=/abs/path/xql-venv-prev \
  uv sync --locked --project ci/previous --python /usr/bin/python3.12 \
  --no-python-downloads
```

Install the package into a scratch library and run the smoke script, which
prints the interpreter, the `xarray_sql` import path, and package versions,
and exits nonzero on failure:

```sh
mkdir -p /abs/path/xql-rlib
R CMD INSTALL --library=/abs/path/xql-rlib .
RETICULATE_PYTHON=/abs/path/xql-venv/bin/python R_LIBS=/abs/path/xql-rlib \
  Rscript --vanilla tools/smoke-xarray-sql.R
```

## Tests

Tests run offline by default and skip the Python integration tests. To run
them, point reticulate at the environment above:

```sh
XQL_RUN_PYTHON_TESTS=true RETICULATE_PYTHON=/abs/path/xql-venv/bin/python \
  Rscript --vanilla -e 'devtools::test(stop_on_failure = TRUE)'
```

## Full check

`tools/check.sh` runs the offline tests, the live tests, and a live
`R CMD check --no-manual` of the built package against one Python environment.
It fails on any test failure, live skip, or check status other than OK.

```sh
XQL_PYTHON=/abs/path/xql-venv/bin/python tools/check.sh
```

CI runs it on pushes to `main` and on pull requests, once per Python stack:
the root uv project (current) on Python 3.15 and `ci/previous` (previous) on
Python 3.12.

## README

Edit `README.Rmd`, then render `README.md`:

```sh
Rscript -e 'rmarkdown::render("README.Rmd")' && rm -f README.html
```
