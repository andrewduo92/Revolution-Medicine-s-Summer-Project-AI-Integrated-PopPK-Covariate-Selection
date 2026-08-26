from __future__ import annotations

import copy
import os
import shutil
import subprocess
import sys
from pathlib import Path

import numpy as np
import pandas as pd
import yaml

from common import (
    resolve_config_path,
    table_dir,
)


HERE = Path(__file__).resolve().parent

SGNN_V3_ENGINE = (
    HERE
    / "sgnn_v3"
    / "sgnn_v3.py"
)

REQUIRED_NATIVE_FILES = (
    "sgnn_v3_final_evidence.csv",
    "sgnn_v3_consensus_evidence.csv",
    "sgnn_v3_run_manifest.json",
    "sgnn_v3_preparation_manifest.json",
    "v3_target_signal.csv",
)

REQUIRED_FINAL_COLUMNS = {
    "TARGET",
    "FEATURE",
    "FEATURE_TYPE",
    "EVIDENCE_CLASS",
}


def _resolve_python(cfg: dict) -> str:
    """
    Interpreter priority:

    1. sgnn.python_executable in project.yml
    2. SGNN_PYTHON environment variable
    3. /opt/python/3.12/bin/python
    4. current Python interpreter
    """

    configured = str(
        (cfg.get("sgnn", {}) or {}).get(
            "python_executable",
            "",
        )
        or ""
    ).strip()

    if configured:
        candidate = Path(configured).expanduser()

        if not candidate.exists():
            raise FileNotFoundError(
                "Configured SGNN Python does not exist: "
                f"{candidate}"
            )

        return str(candidate.resolve())

    env_python = str(
        os.environ.get("SGNN_PYTHON", "")
        or ""
    ).strip()

    if env_python:
        candidate = Path(env_python).expanduser()

        if not candidate.exists():
            raise FileNotFoundError(
                "SGNN_PYTHON points to a missing interpreter: "
                f"{candidate}"
            )

        return str(candidate.resolve())

    preferred = Path(
        "/opt/python/3.12/bin/python"
    )

    if preferred.exists():
        return str(preferred)

    return sys.executable


def _build_runtime_config(
    cfg: dict,
    output_dir: Path,
) -> Path:
    """
    Build a V3-native runtime configuration.

    Existing projects may still contain old V2.4 SGNN keys.
    This adapter translates them while leaving the user's
    stored project.yml untouched.
    """

    runtime = copy.deepcopy(cfg)
    runtime.pop("_config_path", None)

    runtime.setdefault("project", {})
    runtime.setdefault("input", {})
    runtime.setdefault("ai", {})
    runtime.setdefault("sgnn", {})

    # Convert important relative paths to absolute paths so
    # the V3 runtime config is independent of working directory.
    runtime["project"]["root"] = str(
        resolve_config_path(
            cfg,
            cfg["project"]["root"],
        )
    )

    runtime["input"]["subject_level_file"] = str(
        resolve_config_path(
            cfg,
            cfg["input"]["subject_level_file"],
        )
    )

    sgnn = runtime["sgnn"]
    old_sgnn = cfg.get("sgnn", {}) or {}

    sgnn["version"] = "3.0.1"

    sgnn["run_mode"] = str(
        old_sgnn.get(
            "run_mode",
            "full",
        )
        or "full"
    ).lower()

    if sgnn["run_mode"] not in {
        "smoke",
        "full",
    }:
        raise ValueError(
            "sgnn.run_mode must be 'smoke' or 'full'."
        )

    sgnn["device"] = str(
        old_sgnn.get(
            "device",
            "cpu",
        )
        or "cpu"
    )

    sgnn["base_seed"] = int(
        old_sgnn.get(
            "base_seed",
            20260704,
        )
    )

    sgnn["null_seed"] = int(
        old_sgnn.get(
            "null_seed",
            sgnn["base_seed"],
        )
    )

    # New V3 name, with V2.4 compatibility.
    min_cell = old_sgnn.get(
        "min_interaction_cell_count",
        old_sgnn.get(
            "interaction_min_cell_count",
            2,
        ),
    )

    sgnn["min_interaction_cell_count"] = int(
        min_cell
    )

    categorical = list(
        runtime["ai"].get(
            "categorical_covariates",
            [],
        )
        or []
    )

    # By default, candidate interactions are restricted to
    # configured categorical source covariates.
    configured_interactions = old_sgnn.get(
        "interaction_covariates",
        None,
    )

    if configured_interactions is None:
        sgnn["interaction_covariates"] = categorical
    else:
        sgnn["interaction_covariates"] = list(
            configured_interactions
            or []
        )

    continuous = list(
        runtime["ai"].get(
            "continuous_covariates",
            [],
        )
        or []
    )

    # Translate old V2.4 key if present.
    permuted_source = str(
        old_sgnn.get(
            "permuted_null_source",
            old_sgnn.get(
                "permutation_anchor",
                "",
            ),
        )
        or ""
    ).strip()

    if not permuted_source and continuous:
        permuted_source = continuous[0]

    if permuted_source:
        sgnn[
            "permuted_null_source"
        ] = permuted_source

    stratify = old_sgnn.get(
        "population_stratify_by",
        [],
    )

    sgnn[
        "population_stratify_by"
    ] = list(stratify or [])

    # Old V2.4 execution keys are intentionally removed from
    # the V3 runtime configuration.
    for obsolete in (
        "frozen_core_dir",
        "runner_command",
        "precomputed_final_evidence_file",
        "resume_from_checkpoints",
        "entrypoints",
        "interaction_min_cell_count",
        "permutation_anchor",
    ):
        sgnn.pop(obsolete, None)

    runtime_path = (
        output_dir
        / "sgnn_v3_runtime_config.yml"
    )

    with runtime_path.open(
        "w",
        encoding="utf-8",
    ) as handle:

        yaml.safe_dump(
            runtime,
            handle,
            sort_keys=False,
        )

    return runtime_path


def _run_v3(
    cfg: dict,
    output_dir: Path,
    runtime_config: Path,
):
    if not SGNN_V3_ENGINE.exists():
        raise FileNotFoundError(
            "Bundled SGNN V3 engine not found: "
            f"{SGNN_V3_ENGINE}"
        )

    python_exe = _resolve_python(cfg)

    run_mode = str(
        (cfg.get("sgnn", {}) or {}).get(
            "run_mode",
            "full",
        )
        or "full"
    ).lower()

    device = str(
        (cfg.get("sgnn", {}) or {}).get(
            "device",
            "cpu",
        )
        or "cpu"
    )

    command = [
        python_exe,
        str(SGNN_V3_ENGINE),
        "--config",
        str(runtime_config),
        "--output",
        str(output_dir),
        "--run-mode",
        run_mode,
        "--device",
        device,
    ]

    print(
        "Running SGNN V3.0.1",
        flush=True,
    )

    print(
        "SGNN Python:",
        python_exe,
        flush=True,
    )

    print(
        "SGNN engine:",
        SGNN_V3_ENGINE,
        flush=True,
    )

    print(
        "SGNN run mode:",
        run_mode,
        flush=True,
    )

    print(
        "SGNN output:",
        output_dir,
        flush=True,
    )

    cpu_threads = int(
        (cfg.get("sgnn", {}) or {}).get(
            "cpu_threads",
            1,
        )
    )

    if cpu_threads < 1:
        raise ValueError(
            "sgnn.cpu_threads must be >= 1."
        )

    env = os.environ.copy()

    thread_value = str(cpu_threads)

    env["OMP_NUM_THREADS"] = thread_value
    env["MKL_NUM_THREADS"] = thread_value
    env["OPENBLAS_NUM_THREADS"] = thread_value
    env["NUMEXPR_NUM_THREADS"] = thread_value

    print(
        "SGNN CPU threads:",
        cpu_threads,
        flush=True,
    )

    subprocess.run(
        command,
        check=True,
        env=env,
    )


def _verify_native_outputs(
    output_dir: Path,
):
    missing = [
        name
        for name in REQUIRED_NATIVE_FILES
        if not (output_dir / name).exists()
    ]

    if missing:
        raise RuntimeError(
            "SGNN V3 completed without all required "
            f"application outputs: {missing}"
        )


def _compatibility_table(
    v3: pd.DataFrame,
) -> pd.DataFrame:
    """
    Convert native V3 evidence to the legacy SGNN compatibility
    table used by the existing consensus engine.

    V24_CLASS is retained ONLY as a temporary compatibility alias.
    Native scientific interpretation remains V3_CLASS /
    EVIDENCE_CLASS.
    """

    missing = (
        REQUIRED_FINAL_COLUMNS
        - set(v3.columns)
    )

    if missing:
        raise ValueError(
            "SGNN V3 final evidence is missing required columns: "
            f"{sorted(missing)}"
        )

    out = v3.copy()

    out["FEATURE_TYPE"] = (
        out["FEATURE_TYPE"]
        .fillna("MAIN")
        .astype(str)
        .str.upper()
    )

    out["EVIDENCE_CLASS"] = (
        out["EVIDENCE_CLASS"]
        .fillna("NOT_SUPPORTED")
        .astype(str)
        .str.upper()
    )

    if "V3_CLASS" not in out:
        out["V3_CLASS"] = out[
            "EVIDENCE_CLASS"
        ]

    # Temporary legacy alias for the current consensus engine.
    out["V24_CLASS"] = out[
        "EVIDENCE_CLASS"
    ]

    if "RANK" in out:
        out["SGNN_RANK"] = out["RANK"]
    else:
        out["SGNN_RANK"] = (
            out.groupby("TARGET")
            .cumcount()
            + 1
        )

    if "TOP5_FREQUENCY" not in out:
        out["TOP5_FREQUENCY"] = np.nan

    if "POPULATION_SELECTION_FREQUENCY" in out:
        out["POPULATION_FREQUENCY"] = out[
            "POPULATION_SELECTION_FREQUENCY"
        ]
    elif "STABILITY" in out:
        out["POPULATION_FREQUENCY"] = out[
            "STABILITY"
        ]
    else:
        out["POPULATION_FREQUENCY"] = np.nan

    if "SUPPORT" in out:
        eligible = (
            out["SUPPORT"]
            .fillna(False)
            .astype(bool)
        )
    else:
        eligible = out[
            "EVIDENCE_CLASS"
        ].eq("ROBUST")

    if "TARGET_HAS_PREDICTIVE_SIGNAL" in out:
        eligible &= (
            out[
                "TARGET_HAS_PREDICTIVE_SIGNAL"
            ]
            .fillna(False)
            .astype(bool)
        )

    out[
        "ELIGIBLE_FOR_CONSENSUS"
    ] = eligible

    if "PARENT_1" not in out:
        out["PARENT_1"] = ""

    if "PARENT_2" not in out:
        out["PARENT_2"] = ""

    return out


def run(cfg: dict):
    output_dir = table_dir(
        cfg,
        "04_SGNN",
    )

    # Remove stale V2.4 artifacts from previous application runs.
    for stale in output_dir.glob("sgnn_v24_*"):
        if stale.is_file():
            stale.unlink()

    runtime_config = _build_runtime_config(
        cfg,
        output_dir,
    )

    _run_v3(
        cfg,
        output_dir,
        runtime_config,
    )

    _verify_native_outputs(
        output_dir
    )

    final_path = (
        output_dir
        / "sgnn_v3_final_evidence.csv"
    )

    v3 = pd.read_csv(final_path)

    compat = _compatibility_table(v3)

    compat.to_csv(
        output_dir
        / "sgnn_cv_stability_summary.csv",
        index=False,
    )

    compat[
        compat[
            "ELIGIBLE_FOR_CONSENSUS"
        ]
    ].to_csv(
        output_dir
        / "sgnn_eligible_covariates_for_consensus.csv",
        index=False,
    )

    print(
        "SGNN V3.0.1 adapter complete:",
        output_dir,
        flush=True,
    )
