#!/bin/sh
# Every check, from the repository root or anywhere else. Stops at the first
# failure with a non-zero status.
set -eu
cd "$(dirname "$0")/../.."

echo "== format"
air format . --check

echo "== document"
Rscript -e 'devtools::document()'

echo "== tests"
Rscript -e 'devtools::test(stop_on_failure = TRUE)'

echo "== R CMD check"
Rscript -e 'devtools::check(manual = FALSE, error_on = "note")'

echo "== pkgdown"
Rscript -e 'pkgdown::check_pkgdown()'

echo "All checks passed"
