from __future__ import annotations

import argparse
import json
from pathlib import Path

from sgnn_v24_generic_runner import inspect_frozen_core


def main():
    parser = argparse.ArgumentParser(description="Inspect frozen SGNN V2.4 public callable signatures")
    parser.add_argument("--frozen-core-dir", required=True)
    args = parser.parse_args()
    report = inspect_frozen_core(Path(args.frozen_core_dir).expanduser().resolve())
    print(json.dumps(report, indent=2))


if __name__ == "__main__":
    main()
