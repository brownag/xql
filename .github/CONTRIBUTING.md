# Contributing to xql

Agent and repository conventions are in [AGENTS.md](../AGENTS.md).

## Development setup

Build a Python environment from the pinned requirements with a real CPython
3.12 binary (not a pyenv or uv shim). `xarray-sql` installs from a prebuilt
wheel, so no Rust toolchain is needed on Linux x86_64.

```sh
python3.12 -m venv /abs/path/xql-venv
/abs/path/xql-venv/bin/python -m pip install --upgrade pip
/abs/path/xql-venv/bin/python -m pip install -r requirements-python.txt
```

The pins in `requirements-python.txt` are the current tested set.
`ci/requirements-python-previous.txt` holds the previous set, which CI also
checks.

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
`requirements-python.txt` (current) and `ci/requirements-python-previous.txt`
(previous).

## README

Edit `README.Rmd`, then render `README.md`:

```sh
Rscript -e 'rmarkdown::render("README.Rmd")' && rm -f README.html
```
