#!/usr/bin/env bash
set -euo pipefail

if [ "$#" -lt 2 ]; then
  echo "Usage: $0 PROJECT_YML OUTPUT_DIR [smoke|full] [cpu|cuda]" >&2
  exit 2
fi

CONFIG="$1"
OUTPUT="$2"
MODE="${3:-full}"
DEVICE="${4:-}"
PYTHON_BIN="${SGNN_PYTHON:-python}"

ARGS=(
  "$(dirname "$0")/sgnn_v3.py"
  --config "$CONFIG"
  --output "$OUTPUT"
  --run-mode "$MODE"
)

if [ -n "$DEVICE" ]; then
  ARGS+=(--device "$DEVICE")
fi

exec "$PYTHON_BIN" "${ARGS[@]}"
