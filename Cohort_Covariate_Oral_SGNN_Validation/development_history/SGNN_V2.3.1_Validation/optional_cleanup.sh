#!/usr/bin/env bash
set -eu

# Remove V2.3.1 smoke artifacts only. Full scientific outputs are untouched.
PROJECT_ROOT="$(cd "$(dirname "$0")/.." && pwd)"
rm -f "$PROJECT_ROOT"/Results/Reference_Oracle_V231/Checkpoints/v231_smoke_*.csv 2>/dev/null || true
rm -f "$PROJECT_ROOT"/Results/Nonlinear_XOR_Oracle_V231/Checkpoints/v231_smoke_*.csv 2>/dev/null || true
find "$PROJECT_ROOT/SGNN_V2.3.1_Validation/executed" -maxdepth 1 -type f -name '*smoke*' -delete 2>/dev/null || true
find "$PROJECT_ROOT/SGNN_V2.3.1_Validation/logs" -maxdepth 1 -type f -name '*smoke*' -delete 2>/dev/null || true
printf 'Removed V2.3.1 smoke artifacts only.\n'
