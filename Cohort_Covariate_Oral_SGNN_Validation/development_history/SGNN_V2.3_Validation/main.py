#!/usr/bin/env python3
"""Run the frozen SGNN V2.3 oracle-validation notebook suite.

The default is sequential execution. Parallel mode launches independent
Jupyter kernels, but limits concurrency to avoid oversubscribing the 16-thread
Posit CPU node. Reference runs first because scenario notebooks optionally
compare themselves with the completed Reference result.
"""

from __future__ import annotations

import argparse
import csv
import os
import subprocess
import sys
import threading
import time
from concurrent.futures import ThreadPoolExecutor, as_completed
from dataclasses import dataclass, asdict
from datetime import datetime
from pathlib import Path

PACKAGE_ROOT = Path(__file__).resolve().parent
PROJECT_ROOT = PACKAGE_ROOT.parent
NOTEBOOK_DIR = PACKAGE_ROOT / "notebooks"
LOG_DIR = PACKAGE_ROOT / "logs"
EXECUTED_DIR = PACKAGE_ROOT / "executed"
SUMMARY_DIR = PACKAGE_ROOT / "run_summaries"

SCENARIOS = {
    "reference": "01_Reference_Oracle_SGNN_V23_Validation.ipynb",
    "high_iiv": "02_High_IIV_Oracle_SGNN_V23_Validation.ipynb",
    "linearly_dependent": "03_Linearly_Dependent_Oracle_SGNN_V23_Validation.ipynb",
    "low_frequency": "04_Low_Frequency_Categorical_Oracle_SGNN_V23_Validation.ipynb",
    "nonlinear_xor": "05_Nonlinear_XOR_Oracle_SGNN_V23_Validation.ipynb",
    "reduced_n50": "06_Reduced_N50_Oracle_SGNN_V23_Validation.ipynb",
}

REQUIRED_INPUTS = {
    "reference": PROJECT_ROOT / "Reference" / "reference_sgnn_input_oracle.csv",
    "high_iiv": PROJECT_ROOT / "High_IIV" / "high_iiv_sgnn_input_oracle.csv",
    "linearly_dependent": PROJECT_ROOT / "Linearly_Dependent" / "linearly_dependent_sgnn_input_oracle.csv",
    "low_frequency": PROJECT_ROOT / "Low_Frequency_Categorical" / "low_frequency_sgnn_input_oracle.csv",
    "nonlinear_xor": PROJECT_ROOT / "Nonlinear_XOR" / "nonlinear_xor_sgnn_input_oracle.csv",
    "reduced_n50": PROJECT_ROOT / "Reduced_N50" / "reduced_n50_sgnn_input_oracle.csv",
}

_PRINT_LOCK = threading.Lock()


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
        description="Execute the frozen SGNN V2.3 validation suite."
    )
    parser.add_argument(
        "--scenarios",
        nargs="+",
        default=["all"],
        choices=["all", *SCENARIOS.keys()],
        help="Scenarios to execute. Default: all.",
    )
    parser.add_argument(
        "--run-mode",
        choices=["full", "smoke"],
        default="full",
        help="Use smoke only to test code paths; it is not scientific output.",
    )
    parser.add_argument(
        "--parallel",
        action="store_true",
        help="Run non-reference scenarios concurrently.",
    )
    parser.add_argument(
        "--max-workers",
        type=int,
        default=2,
        help="Maximum simultaneous notebooks in parallel mode. Default: 2.",
    )
    parser.add_argument(
        "--threads-per-job",
        type=int,
        default=4,
        help="PyTorch/BLAS CPU threads allocated to each notebook. Default: 4.",
    )
    parser.add_argument(
        "--no-resume",
        action="store_true",
        help="Ignore existing notebook checkpoints.",
    )
    parser.add_argument(
        "--dry-run",
        action="store_true",
        help="Validate and print commands without executing notebooks.",
    )
    parser.add_argument(
        "--list",
        action="store_true",
        help="List available scenarios and exit.",
    )
    return parser.parse_args()


def selected_scenarios(values: list[str]) -> list[str]:
    if "all" in values:
        return list(SCENARIOS)
    # Preserve canonical order and remove duplicates.
    requested = set(values)
    return [name for name in SCENARIOS if name in requested]


def validate_files(names: list[str]) -> None:
    missing = []
    core = PACKAGE_ROOT / "sgnn_v23_core.py"
    if not core.exists():
        missing.append(core)
    for name in names:
        notebook = NOTEBOOK_DIR / SCENARIOS[name]
        input_file = REQUIRED_INPUTS[name]
        if not notebook.exists():
            missing.append(notebook)
        if not input_file.exists():
            missing.append(input_file)
    if missing:
        formatted = "\n".join(f"  - {path}" for path in missing)
        raise FileNotFoundError(f"Required files are missing:\n{formatted}")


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
        sys.executable,
        "-m",
        "jupyter",
        "nbconvert",
        "--to",
        "notebook",
        "--execute",
        str(notebook),
        "--output",
        executed_name,
        "--output-dir",
        str(EXECUTED_DIR),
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

    with _PRINT_LOCK:
        print(f"[{scenario}] notebook: {notebook.name}")
        print(f"[{scenario}] log: {log_file}")
        if dry_run:
            print(f"[{scenario}] DRY RUN: {' '.join(command)}")

    if dry_run:
        return RunResult(
            scenario=scenario,
            notebook=str(notebook),
            status="dry-run",
            return_code=0,
            elapsed_minutes=0.0,
            log_file=str(log_file),
            executed_notebook=str(executed_path),
        )

    start = time.time()
    LOG_DIR.mkdir(parents=True, exist_ok=True)
    EXECUTED_DIR.mkdir(parents=True, exist_ok=True)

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
            with _PRINT_LOCK:
                print(f"[{scenario}] {line}", end="")
        return_code = process.wait()

    elapsed = (time.time() - start) / 60.0
    status = "completed" if return_code == 0 else "failed"
    with _PRINT_LOCK:
        print(f"[{scenario}] {status} in {elapsed:.1f} minutes")

    return RunResult(
        scenario=scenario,
        notebook=str(notebook),
        status=status,
        return_code=return_code,
        elapsed_minutes=elapsed,
        log_file=str(log_file),
        executed_notebook=str(executed_path),
    )


def save_summary(results: list[RunResult]) -> Path:
    SUMMARY_DIR.mkdir(parents=True, exist_ok=True)
    timestamp = datetime.now().strftime("%Y%m%d_%H%M%S")
    path = SUMMARY_DIR / f"validation_run_{timestamp}.csv"
    with path.open("w", newline="", encoding="utf-8") as handle:
        writer = csv.DictWriter(handle, fieldnames=list(asdict(results[0]).keys()))
        writer.writeheader()
        for result in results:
            writer.writerow(asdict(result))
    return path


def main() -> int:
    args = parse_args()
    if args.list:
        for key, notebook in SCENARIOS.items():
            print(f"{key:22s} {notebook}")
        return 0

    names = selected_scenarios(args.scenarios)
    validate_files(names)

    if args.max_workers < 1 or args.threads_per_job < 1:
        raise ValueError("--max-workers and --threads-per-job must be positive.")

    logical_cpus = os.cpu_count() or 1
    planned_workers = args.max_workers if args.parallel else 1
    planned_threads = planned_workers * args.threads_per_job
    if planned_threads > logical_cpus:
        print(
            "WARNING: planned CPU threads exceed visible logical CPUs: "
            f"{planned_threads} > {logical_cpus}. Reduce --max-workers or "
            "--threads-per-job."
        )

    print("Project root:", PROJECT_ROOT)
    print("Run mode:", args.run_mode)
    print("Scenarios:", ", ".join(names))
    print("Resume checkpoints:", not args.no_resume)
    print("Parallel:", args.parallel)
    print("Workers:", planned_workers)
    print("Threads per notebook:", args.threads_per_job)

    results: list[RunResult] = []
    resume = not args.no_resume

    # Run Reference first so optional paired comparisons are available.
    remaining = list(names)
    if "reference" in remaining:
        results.append(run_notebook(
            "reference", args.run_mode, args.threads_per_job, resume, args.dry_run
        ))
        remaining.remove("reference")
        if results[-1].return_code != 0:
            print("Reference failed; scenario execution stopped.")
            summary = save_summary(results)
            print("Summary:", summary)
            return 1

    if args.parallel and remaining:
        workers = min(args.max_workers, len(remaining))
        with ThreadPoolExecutor(max_workers=workers) as pool:
            futures = {
                pool.submit(
                    run_notebook,
                    scenario,
                    args.run_mode,
                    args.threads_per_job,
                    resume,
                    args.dry_run,
                ): scenario
                for scenario in remaining
            }
            for future in as_completed(futures):
                results.append(future.result())
    else:
        for scenario in remaining:
            result = run_notebook(
                scenario, args.run_mode, args.threads_per_job, resume, args.dry_run
            )
            results.append(result)
            if result.return_code != 0:
                print(f"Stopping after failure in {scenario}.")
                break

    summary = save_summary(results)
    print("Run summary:", summary)
    failures = [result for result in results if result.return_code != 0]
    if failures:
        print("Failed scenarios:", ", ".join(r.scenario for r in failures))
        return 1
    print("All requested scenarios completed successfully.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
