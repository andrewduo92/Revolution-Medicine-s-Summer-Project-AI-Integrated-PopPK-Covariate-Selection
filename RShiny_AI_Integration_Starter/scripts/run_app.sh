#!/usr/bin/env bash
set -e
APP_DIR=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$APP_DIR"
exec R -e 'shiny::runApp(".", host="0.0.0.0", port=3838)'
