from __future__ import annotations

import os
import shlex
import shutil
import subprocess
import sys
from pathlib import Path

import numpy as np
import pandas as pd

from common import project_root, table_dir

REQUIRED_V24_COLUMNS = {
    "TARGET", "FEATURE", "FEATURE_TYPE", "V24_CLASS"
}


def _run_external(cfg: dict, output_dir: Path):
    sgnn_cfg = cfg.get("sgnn", {}) or {}
    template = str(sgnn_cfg.get("runner_command", "") or "").strip()
    if not template:
        frozen_core_dir = str(sgnn_cfg.get("frozen_core_dir", "") or "").strip()
        if not frozen_core_dir:
            return False
        runner = Path(__file__).resolve().parent / "sgnn_v24_generic_runner.py"
        template = (
            "{python} " + shlex.quote(str(runner)) +
            " --config {config} --input {input} --output {output} --run-mode full"
        )
    replacements = {
        "{python}": sys.executable,
        "{config}": str(Path(cfg["_config_path"]).resolve()),
        "{input}": str(Path(cfg["input"]["subject_level_file"]).resolve()),
        "{output}": str(output_dir.resolve()),
    }
    command = template
    for key, value in replacements.items():
        command = command.replace(key, shlex.quote(value))
    print("Running frozen SGNN V2.4 command:", command, flush=True)
    subprocess.run(command, shell=True, check=True)
    return True


def _locate_final_evidence(cfg: dict, output_dir: Path) -> Path:
    precomputed = str(cfg.get("sgnn", {}).get("precomputed_final_evidence_file", "") or "").strip()
    if precomputed:
        src = Path(precomputed).resolve()
        if not src.exists():
            raise FileNotFoundError(f"Configured precomputed SGNN evidence does not exist: {src}")
        dest = output_dir / "sgnn_v24_final_evidence.csv"
        shutil.copy2(src, dest)
        return dest
    candidate = output_dir / "sgnn_v24_final_evidence.csv"
    if candidate.exists():
        return candidate
    raise RuntimeError(
        "SGNN V2.4 is intentionally not reimplemented in this starter. "
        "Set sgnn.runner_command to a generic runner around the validated frozen core, "
        "or provide sgnn.precomputed_final_evidence_file. See vendor/README_SGNN_V24.md."
    )


def _compatibility_table(v24: pd.DataFrame) -> pd.DataFrame:
    out = v24.copy()
    if "FEATURE_TYPE" not in out:
        out["FEATURE_TYPE"] = "MAIN"
    out["FEATURE_TYPE"] = out["FEATURE_TYPE"].fillna("MAIN").str.upper()
    out["V24_CLASS"] = out["V24_CLASS"].fillna("NOT_SUPPORTED").str.upper()
    if "SGNN_RANK" not in out:
        rank_source = "MEDIAN_RANK" if "MEDIAN_RANK" in out else None
        if rank_source:
            out["SGNN_RANK"] = out.groupby("TARGET")[rank_source].rank(method="dense", ascending=True)
        else:
            out["SGNN_RANK"] = out.groupby("TARGET").cumcount() + 1
    out["EVIDENCE_CLASS"] = out["V24_CLASS"]
    out["ELIGIBLE_FOR_CONSENSUS"] = out["V24_CLASS"].eq("ROBUST")
    out["IS_NULL_FEATURE"] = out.get("IS_NULL_FEATURE", False)
    out["TOP5_FREQUENCY"] = out.get("TOP5_FREQUENCY", np.nan)
    out["MEDIAN_RANK"] = out.get("MEDIAN_RANK", np.nan)
    out["POPULATION_FREQUENCY"] = out.get("POPULATION_FREQUENCY", np.nan)
    out["TARGET_HAS_PREDICTIVE_SIGNAL"] = out.get("TARGET_HAS_PREDICTIVE_SIGNAL", True)
    out["PARENT_1"] = out.get("PARENT_1", "")
    out["PARENT_2"] = out.get("PARENT_2", "")
    return out


def run(cfg: dict):
    out = table_dir(cfg, "04_SGNN")
    _run_external(cfg, out)
    evidence_file = _locate_final_evidence(cfg, out)
    v24 = pd.read_csv(evidence_file)
    missing = REQUIRED_V24_COLUMNS - set(v24.columns)
    if missing:
        raise ValueError(f"SGNN V2.4 final evidence is missing required columns: {sorted(missing)}")
    compat = _compatibility_table(v24)
    compat.to_csv(out / "sgnn_cv_stability_summary.csv", index=False)
    compat[compat.ELIGIBLE_FOR_CONSENSUS].to_csv(out / "sgnn_eligible_covariates_for_consensus.csv", index=False)
    print(f"SGNN V2.4 adapter complete: {out}")
