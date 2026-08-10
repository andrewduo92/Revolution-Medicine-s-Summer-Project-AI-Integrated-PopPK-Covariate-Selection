#!/usr/bin/env python3
"""Run the SGNN V2.3.1 targeted validation scenarios.

Reference and Nonlinear XOR remain the original development gate. Reduced-N50
is available as a prespecified additional diagnostic scenario. Sequential
execution is the default.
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
    "reference": "01_Reference_Oracle_SGNN_V231_Validation.ipynb",
    "nonlinear_xor": "05_Nonlinear_XOR_Oracle_SGNN_V231_Validation.ipynb",
    "reduced_n50": "06_Reduced_N50_Oracle_SGNN_V231_Validation.ipynb",
}
REQUIRED_INPUTS = {
    "reference": PROJECT_ROOT / "Reference" / "reference_sgnn_input_oracle.csv",
    "nonlinear_xor": PROJECT_ROOT / "Nonlinear_XOR" / "nonlinear_xor_sgnn_input_oracle.csv",
    "reduced_n50": PROJECT_ROOT / "Reduced_N50" / "reduced_n50_sgnn_input_oracle.csv",
}
REQUIRED_V22 = {
    "reference": PROJECT_ROOT / "Results" / "Reference_Oracle_V22" / "Tables" / "reference_oracle_v22_two_level_selection_diagnostic.csv",
    "nonlinear_xor": PROJECT_ROOT / "Results" / "Nonlinear_XOR_Oracle_V22" / "Tables" / "nonlinear_xor_oracle_v22_v22_two_level_selection_diagnostic.csv",
    "reduced_n50": PROJECT_ROOT / "Results" / "Reduced_N50_Oracle_V22" / "Tables" / "reduced_n50_oracle_v22_v22_two_level_selection_diagnostic.csv",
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
        description="Execute targeted SGNN V2.3.1 validation scenarios."
    )
    parser.add_argument(
        "--scenarios",
        nargs="+",
        default=["reference", "nonlinear_xor"],
        choices=[*SCENARIOS.keys()],
        help="Scenarios to execute. Default: reference nonlinear_xor.",
    )
    parser.add_argument(
        "--run-mode",
        choices=["full", "smoke"],
        default="full",
        help="Smoke checks code paths only; full is the scientific run.",
    )
    parser.add_argument(
        "--threads-per-job",
        type=int,
        default=4,
        help="PyTorch/BLAS CPU threads for the active notebook. Default: 4.",
    )
    parser.add_argument(
        "--no-resume",
        action="store_true",
        help="Ignore existing V2.3.1 checkpoints.",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="Validate files and print the notebook commands without executing.",
    )
    parser.add_argument("--list", action="store_true", help="List scenarios and exit.")
    return parser.parse_args()


def selected_scenarios(values: list[str]) -> list[str]:
    requested = set(values)
    return [name for name in SCENARIOS if name in requested]


def validate_files(names: list[str]) -> None:
    missing: list[Path] = []
    for core_name in ["sgnn_v231_core.py", "sgnn_v22_frozen_core.py"]:
        path = PACKAGE_ROOT / core_name
        if not path.exists():
            missing.append(path)
    for name in names:
        for path in [
            NOTEBOOK_DIR / SCENARIOS[name],
            REQUIRED_INPUTS[name],
            REQUIRED_V22[name],
        ]:
            if not path.exists():
                missing.append(path)
    if missing:
        raise FileNotFoundError(
            "Required files are missing:\n" + "\n".join(f"  - {p}" for p in missing)
        )


def run_notebook(
    scenario: str,
    run_mode: str,
    threads_per_job: int,
    resume: bool,
    dry_run: bool,
) -> RunResult:
    notebook = NOTEBOOK_DIR / SCENARIOS[scenario]
    timestamp = datetime.now().strftime("%Y%m%d_%H%M%S")
    log_file = LOG_DIR / f"{timestamp}_{scenario}_{run_mode}.log"
    executed_name = f"{notebook.stem}_{timestamp}_executed.ipynb"
    executed_path = EXECUTED_DIR / executed_name
    command = [
        sys.executable, "-m", "jupyter", "nbconvert",
        "--to", "notebook", "--execute", str(notebook),
        "--output", executed_name, "--output-dir", str(EXECUTED_DIR),
        "--ExecutePreprocessor.timeout=-1",
        "--ExecutePreprocessor.kernel_name=python3",
    ]
    env = os.environ.copy()
    env.update({
        "SGNN_RUN_MODE": run_mode,
        "SGNN_RESUME": "1" if resume else "0",
        "SGNN_TORCH_THREADS": str(threads_per_job),
        "OMP_NUM_THREADS": str(threads_per_job),
        "MKL_NUM_THREADS": str(threads_per_job),
        "OPENBLAS_NUM_THREADS": str(threads_per_job),
        "NUMEXPR_NUM_THREADS": str(threads_per_job),
        "PYTHONUNBUFFERED": "1",
    })

    print(f"[{scenario}] notebook: {notebook.name}")
    print(f"[{scenario}] log: {log_file}")
    if dry_run:
        print(f"[{scenario}] DRY RUN: {' '.join(command)}")
        return RunResult(scenario, str(notebook), "dry-run", 0, 0.0, str(log_file), str(executed_path))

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
        return_code = process.wait()
    elapsed = (time.time() - start) / 60.0
    status = "completed" if return_code == 0 else "failed"
    print(f"[{scenario}] {status} in {elapsed:.1f} minutes")
    return RunResult(
        scenario, str(notebook), status, return_code, elapsed,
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
        raise ValueError("--threads-per-job must be positive.")
    names = selected_scenarios(args.scenarios)
    validate_files(names)

    print("Project root:", PROJECT_ROOT)
    print("Run mode:", args.run_mode)
    print("Scenarios:", ", ".join(names))
    print("Resume checkpoints:", not args.no_resume)
    print("Parallel: False")
    print("Workers: 1")
    print("Threads per notebook:", args.threads_per_job)

    results: list[RunResult] = []
    for name in names:
        result = run_notebook(
            name, args.run_mode, args.threads_per_job,
            resume=not args.no_resume, dry_run=args.dry_run,
        )
        results.append(result)
        if result.return_code != 0:
            print(f"Stopping after failed scenario: {name}")
            break

    if results:
        summary = save_summary(results)
        print("Run summary:", summary)
    if any(result.return_code != 0 for result in results):
        return 1
    print("All requested scenarios completed successfully.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
