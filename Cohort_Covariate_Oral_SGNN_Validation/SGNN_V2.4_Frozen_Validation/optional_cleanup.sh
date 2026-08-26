#!/usr/bin/env bash
set -eu
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
rm -rf "$ROOT/SGNN_V2.4_Frozen_Validation/executed"/*
rm -rf "$ROOT/SGNN_V2.4_Frozen_Validation/logs"/*
echo "Removed executed notebooks and logs. Results/checkpoints were not deleted."
