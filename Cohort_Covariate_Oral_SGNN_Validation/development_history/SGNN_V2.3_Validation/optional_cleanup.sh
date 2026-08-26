#!/usr/bin/env bash
set -euo pipefail

ROOT="${1:-$PWD}"
cd "$ROOT"
mkdir -p Archive/Comparison_Bundles

for file in \
  reduced_n50_analysis_bundle.zip \
  reference_v1_v21_v23_key_comparison.zip \
  reference_v1_v2_comparison_bundle.zip \
  sgnn_validation_analysis_bundle.zip; do
  if [[ -f "$file" ]]; then
    mv "$file" Archive/Comparison_Bundles/
    echo "Archived $file"
  fi
done

find . -type d -name __pycache__ -prune -exec rm -rf {} +
echo "Optional cleanup complete. Source notebooks, cohort folders, and Results were not moved."
