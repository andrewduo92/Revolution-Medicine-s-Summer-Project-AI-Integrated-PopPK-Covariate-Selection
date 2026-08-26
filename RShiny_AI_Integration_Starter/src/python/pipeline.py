from __future__ import annotations

import argparse
import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

from common import load_config
import consensus_engine
import shap_engine
import sgnn_v3_adapter
import xgboost_engine

STAGE_FUNCS = {
    "xgboost": xgboost_engine.run,
    "shap": shap_engine.run,
    "sgnn": sgnn_v3_adapter.run,
    "consensus": consensus_engine.run,
}


def main():
    parser = argparse.ArgumentParser(description="AI-integrated PopPK Arm 2 pipeline")
    parser.add_argument("--config", required=True)
    parser.add_argument("--stages", default="xgboost,shap,sgnn,consensus")
    args = parser.parse_args()
    cfg = load_config(args.config)
    requested = [x.strip().lower() for x in args.stages.split(",") if x.strip()]
    unknown = [x for x in requested if x not in STAGE_FUNCS]
    if unknown:
        raise ValueError(f"Unknown stages: {unknown}")
    for stage in requested:
        print("=" * 80, flush=True)
        print(f"Running stage: {stage}", flush=True)
        STAGE_FUNCS[stage](cfg)
    print("AI pipeline finished successfully.", flush=True)


if __name__ == "__main__":
    main()
