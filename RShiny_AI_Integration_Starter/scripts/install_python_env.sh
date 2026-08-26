#!/usr/bin/env bash
set -e
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
python3 -m venv "$ROOT/.venv"
"$ROOT/.venv/bin/python" -m pip install --upgrade pip
"$ROOT/.venv/bin/pip" install -r "$ROOT/src/python/requirements.txt"
echo "Python environment created at $ROOT/.venv"
echo "Set: export AI_PYTHON=$ROOT/.venv/bin/python"
