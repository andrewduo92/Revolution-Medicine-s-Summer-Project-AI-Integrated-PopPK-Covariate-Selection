#!/usr/bin/env bash
set -e
if [ "$#" -lt 1 ]; then
  echo "Usage: $0 PROJECT_CONFIG_YML [stages]"
  exit 2
fi
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
PYTHON_BIN="${AI_PYTHON:-python3}"
STAGES="${2:-xgboost,shap,sgnn,consensus}"
exec "$PYTHON_BIN" "$ROOT/src/python/pipeline.py" --config "$1" --stages "$STAGES"
