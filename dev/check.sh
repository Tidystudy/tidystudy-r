#!/usr/bin/env bash
# Builds the package and runs R CMD check in a temporary folder.
# Stops with an error if the check reports an error or a warning.
set -euo pipefail
src="$(pwd)"
work="$(mktemp -d)"
cd "$work"
R CMD build "$src"
_R_CHECK_FORCE_SUGGESTS_=false R CMD check --no-manual --as-cran tidystudy_*.tar.gz
log=tidystudy.Rcheck/00check.log
tail -n 12 "$log"
if grep -Eq "(ERROR|WARNING)$" "$log"; then
  exit 1
fi
