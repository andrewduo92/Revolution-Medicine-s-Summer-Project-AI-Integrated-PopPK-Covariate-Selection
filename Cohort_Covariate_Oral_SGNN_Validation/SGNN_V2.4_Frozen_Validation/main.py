#!/usr/bin/env python3
"""Run the frozen SGNN V2.4 validation pipeline.

For each selected scenario the runner executes three frozen stages sequentially:
  1. V2.3.1 candidate + interaction/ablation stage
  2. V2.3.2 subject-composition interaction audit
  3. V2.4 conditional/main population-evidence audit

No thresholds or architecture settings are changed between scenarios.
"""
from __future__ import annotations

import argparse
import csv
import os
import subprocess
import sys
import time
from dataclasses import asdict, dataclass
from datetime import datetime
from pathlib import Path

PACKAGE_ROOT = Path(__file__).resolve().parent
PROJECT_ROOT = PACKAGE_ROOT.parent
NOTEBOOK_DIR = PACKAGE_ROOT / "notebooks"
LOG_DIR = PACKAGE_ROOT / "logs"
EXECUTED_DIR = PACKAGE_ROOT / "executed"
SUMMARY_DIR = PACKAGE_ROOT / "run_summaries"

SCENARIOS = {
    "high_iiv": {
        "input": PROJECT_ROOT / "High_IIV" / "high_iiv_sgnn_input_oracle.csv",
        "v22": PROJECT_ROOT / "Results" / "High_IIV_Oracle_V22" / "Tables" / "high_iiv_oracle_v22_v22_two_level_selection_diagnostic.csv",
        "stages": {
            "v231": "03_High_IIV_Oracle_SGNN_V231_Frozen.ipynb",
            "v232": "03_High_IIV_Oracle_SGNN_V232_Frozen.ipynb",
            "v24": "03_High_IIV_Oracle_SGNN_V24_Frozen.ipynb",
        },
    },
    "linearly_dependent": {
        "input": PROJECT_ROOT / "Linearly_Dependent" / "linearly_dependent_sgnn_input_oracle.csv",
        "v22": PROJECT_ROOT / "Results" / "Linearly_Dependent_Oracle_V22" / "Tables" / "linearly_dependent_oracle_v22_v22_two_level_selection_diagnostic.csv",
        "stages": {
            "v231": "04_Linearly_Dependent_Oracle_SGNN_V231_Frozen.ipynb",
            "v232": "04_Linearly_Dependent_Oracle_SGNN_V232_Frozen.ipynb",
            "v24": "04_Linearly_Dependent_Oracle_SGNN_V24_Frozen.ipynb",
        },
    },
    "low_frequency": {
        "input": PROJECT_ROOT / "Low_Frequency_Categorical" / "low_frequency_sgnn_input_oracle.csv",
        "v22": PROJECT_ROOT / "Results" / "Low_Frequency_Categorical_Oracle_V22" / "Tables" / "low_frequency_oracle_v22_v22_two_level_selection_diagnostic.csv",
        "stages": {
            "v231": "05_Low_Frequency_Categorical_Oracle_SGNN_V231_Frozen.ipynb",
            "v232": "05_Low_Frequency_Categorical_Oracle_SGNN_V232_Frozen.ipynb",
            "v24": "05_Low_Frequency_Categorical_Oracle_SGNN_V24_Frozen.ipynb",
        },
    },
}
STAGE_ORDER = ["v231", "v232", "v24"]


@dataclass
class RunResult:
    scenario: str
    stage: str
    notebook: str
    status: str
    return_code: int
    elapsed_minutes: float
    log_file: str
    executed_notebook: str


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Execute frozen SGNN V2.4 validation on held-out stress scenarios."
    )
    parser.add_argument(
        "--scenarios", nargs="+",
        default=["high_iiv", "linearly_dependent", "low_frequency"],
        choices=list(SCENARIOS),
        help="Scenarios to execute.",
    )
    parser.add_argument(
        "--run-mode", choices=["full", "smoke"], default="full",
        help="Smoke exercises all code paths; full uses the frozen prespecified settings.",
    )
    parser.add_argument(
        "--threads-per-job", type=int, default=4,
        help="PyTorch/BLAS CPU threads for the active notebook. Default: 4.",
    )
    parser.add_argument(
        "--start-stage", choices=STAGE_ORDER, default="v231",
        help="Start at this pipeline stage. Use only when earlier stage outputs already exist.",
    )
    parser.add_argument(
        "--no-resume", action="store_true",
        help="Ignore existing stage checkpoints.",
    )
    parser.add_argument("--dry-run", action="store_true")
    parser.add_argument("--list", action="store_true")
    return parser.parse_args()


def selected_scenarios(values: list[str]) -> list[str]:
    requested = set(values)
    return [name for name in SCENARIOS if name in requested]


def stages_from(start_stage: str) -> list[str]:
    return STAGE_ORDER[STAGE_ORDER.index(start_stage):]


def validate_static_files(names: list[str], stages: list[str]) -> None:
    missing: list[Path] = []
    for core in [
        "sgnn_v22_frozen_core.py",
        "sgnn_v231_core.py",
        "sgnn_v232_core.py",
        "sgnn_v24_core.py",
    ]:
        p = PACKAGE_ROOT / core
        if not p.exists():
            missing.append(p)

    for name in names:
        spec = SCENARIOS[name]
        for p in [spec["input"], spec["v22"]]:
            if not p.exists():
                missing.append(p)
        for stage in stages:
            p = NOTEBOOK_DIR / spec["stages"][stage]
            if not p.exists():
                missing.append(p)

    if missing:
        raise FileNotFoundError(
            "Required files are missing:\n" + "\n".join(f"  - {p}" for p in missing)
        )


def run_notebook(
    scenario: str,
    stage: str,
    run_mode: str,
    threads: int,
    resume: bool,
    dry_run: bool,
) -> RunResult:
    notebook = NOTEBOOK_DIR / SCENARIOS[scenario]["stages"][stage]
    stamp = datetime.now().strftime("%Y%m%d_%H%M%S")
    log_file = LOG_DIR / f"{stamp}_{scenario}_{stage}_{run_mode}.log"
    executed_name = f"{notebook.stem}_{stamp}_executed.ipynb"
    executed_path = EXECUTED_DIR / executed_name

    command = [
        sys.executable, "-m", "jupyter", "nbconvert",
        "--to", "notebook", "--execute", str(notebook),
        "--output", executed_name,
        "--output-dir", str(EXECUTED_DIR),
        "--ExecutePreprocessor.timeout=-1",
        "--ExecutePreprocessor.kernel_name=python3",
    ]
    env = os.environ.copy()
    env.update({
        "SGNN_RUN_MODE": run_mode,
        "SGNN_RESUME": "1" if resume else "0",
        "SGNN_TORCH_THREADS": str(threads),
        "OMP_NUM_THREADS": str(threads),
        "MKL_NUM_THREADS": str(threads),
        "OPENBLAS_NUM_THREADS": str(threads),
        "NUMEXPR_NUM_THREADS": str(threads),
        "PYTHONUNBUFFERED": "1",
    })

    print(f"[{scenario}:{stage}] notebook: {notebook.name}")
    print(f"[{scenario}:{stage}] log: {log_file}")
    if dry_run:
        print(f"[{scenario}:{stage}] DRY RUN: {' '.join(command)}")
        return RunResult(
            scenario, stage, str(notebook), "dry-run", 0, 0.0,
            str(log_file), str(executed_path),
        )

    LOG_DIR.mkdir(parents=True, exist_ok=True)
    EXECUTED_DIR.mkdir(parents=True, exist_ok=True)
    start = time.time()
    with log_file.open("w", encoding="utf-8") as log:
        process = subprocess.Popen(
            command,
            cwd=PROJECT_ROOT,
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.STDOUT,
            text=True,
            bufsize=1,
        )
        assert process.stdout is not None
        for line in process.stdout:
            log.write(line)
            log.flush()
            print(f"[{scenario}:{stage}] {line}", end="")
        rc = process.wait()

    elapsed = (time.time() - start) / 60.0
    status = "completed" if rc == 0 else "failed"
    print(f"[{scenario}:{stage}] {status} in {elapsed:.1f} minutes")
    return RunResult(
        scenario, stage, str(notebook), status, rc, elapsed,
        str(log_file), str(executed_path),
    )


def save_summary(results: list[RunResult]) -> Path:
    SUMMARY_DIR.mkdir(parents=True, exist_ok=True)
    path = SUMMARY_DIR / f"validation_run_{datetime.now().strftime('%Y%m%d_%H%M%S')}.csv"
    with path.open("w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(asdict(results[0]).keys()))
        writer.writeheader()
        for result in results:
            writer.writerow(asdict(result))
    return path


def main() -> int:
    args = parse_args()
    if args.list:
        for name, spec in SCENARIOS.items():
            print(name)
            for stage in STAGE_ORDER:
                print(f"  {stage}: {spec['stages'][stage]}")
        return 0

    if args.threads_per_job < 1:
        raise ValueError("--threads-per-job must be positive")

    names = selected_scenarios(args.scenarios)
    stages = stages_from(args.start_stage)
    validate_static_files(names, stages)

    print("Project root:", PROJECT_ROOT)
    print("Run mode:", args.run_mode)
    print("Scenarios:", ", ".join(names))
    print("Stages:", " -> ".join(stages))
    print("Resume checkpoints:", not args.no_resume)
    print("Parallel: False")
    print("Workers: 1")
    print("Threads per notebook:", args.threads_per_job)
    print("Frozen policy: V2.3.1 -> V2.3.2 -> V2.4; no scenario-specific tuning.")

    results: list[RunResult] = []
    for scenario in names:
        for stage in stages:
            result = run_notebook(
                scenario=scenario,
                stage=stage,
                run_mode=args.run_mode,
                threads=args.threads_per_job,
                resume=not args.no_resume,
                dry_run=args.dry_run,
            )
            results.append(result)
            if result.return_code != 0:
                print("Stopping after failed stage:", scenario, stage)
                if results:
                    print("Run summary:", save_summary(results))
                return 1

    if results:
        print("Run summary:", save_summary(results))
    print("All requested frozen validation stages completed successfully.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
