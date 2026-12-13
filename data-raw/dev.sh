#!/usr/bin/env bash
#
# Short script to make testing and updating easier.Run after every change:
#
#   system("./data-raw/dev.sh")
#
# 1. roxygenise: rebuild NAMESPACE and man/ from the #' comments in R/
# 2. reinstall:  copy the current source into R library, so that
#                library(DummyOpenSAFELY) loads the freshest code 
# 3. test:       run tests/testthat against that installed copy
#
# Stop at the first failure:
#   -e  exit as soon as any command fails
#   -u  treat unset variables as an error
#   -o pipefail  a pipeline fails if any command in it fails, not just the last
set -euo pipefail

# Move to the package root (the folder above this script), so the script
# works no matter which folder you call it from.
cd "$(dirname "$0")/.."

echo "==> Roxygenising"
Rscript -e 'roxygen2::roxygenise()'

echo "==> Installing"
# --no-multiarch: build for this machine's architecture only (quicker).
R CMD INSTALL --no-multiarch .

echo "==> Testing"
# load_package = "installed" tests the copy we just installed, i.e. exactly
# what a user would get. Tests still run inside the package namespace, so
# they can reach internal (unexported) functions.
# stop_on_failure = TRUE makes Rscript exit with an error if any test fails,
# which `set -e` above then turns into a failed script.
Rscript -e 'testthat::test_dir(
  "tests/testthat",
  package = "DummyOpenSAFELY",
  load_package = "installed",
  stop_on_failure = TRUE
)'

echo "==> All done"
