#!/usr/bin/env python3
"""Run targeted SGNN V2.4 population-stability validation.

V2.4 is intentionally limited to Nonlinear XOR and Reduced-N50 during method
development. It uses completed V2.3.1 main-effect candidates and frozen V2.3.2
interaction decisions, then re-audits main effects across the same subject
compositions. Sequential execution is the default and only mode.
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
    "nonlinear_xor": "05_Nonlinear_XOR_Oracle_SGNN_V24_Validation.ipynb",
    "reduced_n50": "06_Reduced_N50_Oracle_SGNN_V24_Validation.ipynb",
}
REQUIRED_INPUTS = {
    "nonlinear_xor": PROJECT_ROOT / "Nonlinear_XOR" / "nonlinear_xor_sgnn_input_oracle.csv",
    "reduced_n50": PROJECT_ROOT / "Reduced_N50" / "reduced_n50_sgnn_input_oracle.csv",
}
PREFIXES = {
    "nonlinear_xor": ("Nonlinear_XOR_Oracle", "nonlinear_xor_oracle"),
    "reduced_n50": ("Reduced_N50_Oracle", "reduced_n50_oracle"),
}


@dataclass
class RunResult:
    scenario: str
    notebook: str
    status: str
    return_code: int
    elapsed_minutes: float
    log_file: str
    executed_notebook: str


def parse_args() -> argparse.Namespace:
    parser = argparse.ArgumentParser(
        description="Execute SGNN V2.4 conditional population-stability audits."
    )
    parser.add_argument(
        "--scenarios", nargs="+", default=["nonlinear_xor", "reduced_n50"],
        choices=list(SCENARIOS),
        help="Scenarios to execute. Default: nonlinear_xor reduced_n50.",
    )
    parser.add_argument(
        "--run-mode", choices=["full", "smoke"], default="full",
        help="Smoke exercises code paths; full runs the prespecified 20-resample audit.",
    )
    parser.add_argument(
        "--threads-per-job", type=int, default=4,
        help="PyTorch/BLAS CPU threads for the active notebook. Default: 4.",
    )
    parser.add_argument(
        "--no-resume", action="store_true",
        help="Ignore existing V2.4 resample checkpoints.",
    )
    parser.add_argument("--dry-run", action="store_true")
    parser.add_argument("--list", action="store_true")
    return parser.parse_args()


def selected_scenarios(values: list[str]) -> list[str]:
    requested = set(values)
    return [name for name in SCENARIOS if name in requested]


def validate_files(names: list[str]) -> None:
    missing: list[Path] = []
    for core in [
        "sgnn_v22_frozen_core.py",
        "sgnn_v231_core.py",
        "sgnn_v232_core.py",
        "sgnn_v24_core.py",
    ]:
        path = PACKAGE_ROOT / core
        if not path.exists():
            missing.append(path)

    for name in names:
        result_stem, prefix = PREFIXES[name]
        required = [
            NOTEBOOK_DIR / SCENARIOS[name],
            REQUIRED_INPUTS[name],
            PROJECT_ROOT / "Results" / f"{result_stem}_V231" / "Tables" / f"{prefix}_v231_final_selection.csv",
            PROJECT_ROOT / "Results" / f"{result_stem}_V231" / "Tables" / f"{prefix}_v231_target_signal_rule.csv",
            PROJECT_ROOT / "Results" / f"{result_stem}_V232" / "Tables" / f"{prefix}_v232_interaction_filter_v232.csv",
        ]
        missing.extend([p for p in required if not p.exists()])

    if missing:
        raise FileNotFoundError(
            "Required files are missing:\n" + "\n".join(f"  - {p}" for p in missing)
        )


def run_notebook(
    scenario: str,
    run_mode: str,
    threads: int,
    resume: bool,
    dry_run: bool,
) -> RunResult:
    notebook = NOTEBOOK_DIR / SCENARIOS[scenario]
    stamp = datetime.now().strftime("%Y%m%d_%H%M%S")
    log_file = LOG_DIR / f"{stamp}_{scenario}_{run_mode}.log"
    executed_name = f"{notebook.stem}_{stamp}_executed.ipynb"
    executed_path = EXECUTED_DIR / executed_name
    command = [
        sys.executable, "-m", "jupyter", "nbconvert", "--to", "notebook", "--execute", str(notebook),
        "--output", executed_name, "--output-dir", str(EXECUTED_DIR),
        "--ExecutePreprocessor.timeout=-1", "--ExecutePreprocessor.kernel_name=python3",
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

    print(f"[{scenario}] notebook: {notebook.name}")
    print(f"[{scenario}] log: {log_file}")
    if dry_run:
        print(f"[{scenario}] DRY RUN: {' '.join(command)}")
        return RunResult(
            scenario, str(notebook), "dry-run", 0, 0.0,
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
            print(f"[{scenario}] {line}", end="")
        rc = process.wait()
    elapsed = (time.time() - start) / 60.0
    status = "completed" if rc == 0 else "failed"
    print(f"[{scenario}] {status} in {elapsed:.1f} minutes")
    return RunResult(
        scenario, str(notebook), status, rc, elapsed,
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
        for name, notebook in SCENARIOS.items():
            print(f"{name:18s} {notebook}")
        return 0
    if args.threads_per_job < 1:
        raise ValueError("--threads-per-job must be positive")

    names = selected_scenarios(args.scenarios)
    validate_files(names)
    print("Project root:", PROJECT_ROOT)
    print("Run mode:", args.run_mode)
    print("Scenarios:", ", ".join(names))
    print("Resume checkpoints:", not args.no_resume)
    print("Parallel: False")
    print("Workers: 1")
    print("Threads per notebook:", args.threads_per_job)
    print("Full-mode audit: 20 x 80% subject subsamples per scenario")
    print("Interaction decisions: frozen from completed V2.3.2")

    results: list[RunResult] = []
    for name in names:
        result = run_notebook(
            name,
            args.run_mode,
            args.threads_per_job,
            not args.no_resume,
            args.dry_run,
        )
        results.append(result)
        if result.return_code != 0:
            print("Stopping after failed scenario:", name)
            break

    if results:
        summary = save_summary(results)
        print("Run summary:", summary)
    if any(r.return_code != 0 for r in results):
        return 1
    print("All requested scenarios completed successfully.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
