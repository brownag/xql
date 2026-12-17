SHELL := /bin/bash

R       ?= R
RSCRIPT ?= Rscript
# Use the py_require() uv environment, not ~/.virtualenvs/r-reticulate.
README_PYTHON ?= managed

.PHONY: help document readme build check test test-python install clean

.DEFAULT_GOAL := help

help: ## Show this help message
	@awk 'BEGIN {FS = ":.*?## "} /^[a-zA-Z_-]+:.*?## / { printf "  \033[36m%-15s\033[0m %s\n", $$1, $$2 }' $(MAKEFILE_LIST)

document: ## Regenerate NAMESPACE and man/ with roxygen2
	$(RSCRIPT) -e "roxygen2::roxygenise()"

readme: ## Render README.Rmd to README.md
	RETICULATE_PYTHON=$(README_PYTHON) $(RSCRIPT) -e "rmarkdown::render('README.Rmd', quiet = TRUE)" && rm -f README.html

build: ## Build the R source package tarball
	$(R) CMD build .

check: build ## Build and run R CMD check on the source tarball
	@tarball=$$($(RSCRIPT) -e 'd <- read.dcf("DESCRIPTION"); cat(sprintf("%s_%s.tar.gz", d[1, "Package"], d[1, "Version"]))'); \
	$(R) CMD check --no-manual "$$tarball"

test: ## Run unit tests (set XQL_RUN_PYTHON_TESTS=true for Python tests)
	$(RSCRIPT) -e "testthat::test_local()"

test-python: ## Run full test suite including Python integration tests
	XQL_RUN_PYTHON_TESTS=true $(RSCRIPT) -e "testthat::test_local()"

install: ## Install the package locally
	$(R) CMD INSTALL .

clean: ## Remove build, check, and preview artifacts
	@rm -rf xql_*.tar.gz xql.Rcheck README.html || true
