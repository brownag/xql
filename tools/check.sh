#!/usr/bin/env bash
# Local gate: offline suite, live suite, and live R CMD check on one Python stack.
set -euo pipefail
: "${XQL_PYTHON:?set XQL_PYTHON to the Python interpreter to test against}"
cd "$(dirname "$0")/.."
mkdir -p /tmp/opencode
tmp=$(mktemp -d /tmp/opencode/xql-check.XXXXXX)
trap 'rm -rf "$tmp"' EXIT

# $1 = require live (TRUE/FALSE); prints counts, fails on failures (and skips if live).
run_tests() {
  Rscript --vanilla -e '
    live <- identical(commandArgs(TRUE)[1], "TRUE")
    df <- as.data.frame(devtools::test(reporter = "summary", stop_on_failure = FALSE))
    n <- function(x) sum(df[[x]])
    cat(sprintf("%d passed, %d failed, %d skipped\n", n("passed"), n("failed") + sum(df$error), n("skipped")))
    if (n("failed") + sum(df$error) > 0 || (live && n("skipped") > 0)) quit(status = 1)
  ' "$1"
}

step() { # name, command...
  local name=$1; shift
  local out
  if out=$("$@" 2>&1); then
    echo "PASS $name: $(tail -n 1 <<<"$out")"
  else
    echo "FAIL $name"; echo "$out"; exit 1
  fi
}

step "offline tests" env -u XQL_RUN_PYTHON_TESTS -u RETICULATE_PYTHON bash -c "$(declare -f run_tests); run_tests FALSE"
step "live tests" env XQL_RUN_PYTHON_TESTS=true RETICULATE_PYTHON="$XQL_PYTHON" \
  bash -c "$(declare -f run_tests); run_tests TRUE"

root=$PWD
# Paths go in as arguments; on failure the log is printed before cleanup.
step "build" bash -c 'cd "$1" && { R CMD build "$2" >build.log 2>&1 || { cat build.log; exit 1; }; } && ls *.tar.gz' _ "$tmp" "$root"
step "R CMD check" bash -c 'cd "$1" && XQL_RUN_PYTHON_TESTS=true RETICULATE_PYTHON="$2" \
  R CMD check --no-manual *.tar.gz >check.log 2>&1; grep "^Status: OK" check.log || { cat check.log xql.Rcheck/tests/*.Rout.fail 2>/dev/null; exit 1; }' _ "$tmp" "$XQL_PYTHON"
