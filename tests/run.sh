#!/usr/bin/env bash
# Run the offline release checks from the BEAR project root.
set -euo pipefail

for test in correlation_derivation trial_percentage_derivation mix write_summary \
            doi_lookup doi_enrichment; do
  printf '\nRunning test_%s.R\n' "$test"
  Rscript --vanilla "tests/test_${test}.R"
done
