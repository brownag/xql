#!/usr/bin/env bash
# Local gate: offline suite, live suite on two Python stacks, live R CMD check.
set -euo pipefail
: "${XQL_PYTHON_CURRENT:?set XQL_PYTHON_CURRENT to the current-stack interpreter}"
: "${XQL_PYTHON_PREVIOUS:?set XQL_PYTHON_PREVIOUS to the previous-stack interpreter}"
cd "$(dirname "$0")/.."
mkdir -p /tmp/opencode
tmp=$(mktemp -d /tmp/opencode/xql-check.XXXXXX)
trap 'rm -rf "$tmp"' EXIT

# $1 = require live (TRUE/FALSE); prints counts, fails on failures (and skips if live).
run_tests() {
  Rscript --vanilla -e '
    live <- identical(commandArgs(TRUE)[1], "TRUE")
    df <- as.data.frame(devtools::test(reporter = "silent", stop_on_failure = FALSE))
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
    echo "FAIL $name"; tail -n 30 <<<"$out"; exit 1
  fi
}

step "offline tests" env -u XQL_RUN_PYTHON_TESTS -u RETICULATE_PYTHON bash -c "$(declare -f run_tests); run_tests FALSE"
for which in CURRENT PREVIOUS; do
  var=XQL_PYTHON_$which
  step "live tests ($which)" env XQL_RUN_PYTHON_TESTS=true RETICULATE_PYTHON="${!var}" \
    bash -c "$(declare -f run_tests); run_tests TRUE"
done

root=$PWD
step "build" bash -c "cd '$tmp' && R CMD build '$root' >build.log 2>&1 && ls *.tar.gz"
step "R CMD check" bash -c "cd '$tmp' && XQL_RUN_PYTHON_TESTS=true RETICULATE_PYTHON='$XQL_PYTHON_CURRENT' \\
  R CMD check --no-manual *.tar.gz >check.log 2>&1; grep '^Status: OK' check.log"
