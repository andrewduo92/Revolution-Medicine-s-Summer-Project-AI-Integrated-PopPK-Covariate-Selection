from __future__ import annotations

import argparse
import inspect
import json
import os
import sys
from dataclasses import dataclass
from itertools import combinations
from pathlib import Path
from typing import Any, Callable

import numpy as np
import pandas as pd
import yaml

FROZEN_MODULES = (
    "sgnn_v22_frozen_core",
    "sgnn_v231_core",
    "sgnn_v232_core",
    "sgnn_v24_core",
)

PREFERRED_ENTRYPOINTS = (
    "run_generic_application",
    "run_generic",
    "run_analysis",
    "run_stage",
    "run_v24",
    "run",
)

FINAL_REQUIRED_COLUMNS = ("TARGET", "FEATURE", "FEATURE_TYPE", "V24_CLASS")


@dataclass(frozen=True)
class PreparedInput:
    data: pd.DataFrame
    id_column: str
    targets: list[str]
    continuous_features: list[str]
    categorical_features: list[str]
    encoded_features: list[str]
    binary_features: list[str]
    interaction_pairs: list[tuple[str, str]]
    null_features: list[str]
    feature_map: pd.DataFrame


def _read_yaml(path: Path) -> dict[str, Any]:
    with path.open("r", encoding="utf-8") as handle:
        return yaml.safe_load(handle) or {}


def _resolve_path(value: str | os.PathLike[str], base: Path) -> Path:
    p = Path(value).expanduser()
    if not p.is_absolute():
        p = base / p
    return p.resolve()


def _slug(value: Any) -> str:
    text = str(value)
    safe = []
    for ch in text:
        if ch.isalnum() or ch in ("_", "-"):
            safe.append(ch)
        else:
            safe.append("_")
    out = "".join(safe).strip("_")
    return out or "LEVEL"


def _validate_base_table(df: pd.DataFrame, id_column: str, targets: list[str], features: list[str]) -> None:
    required = [id_column, *targets, *features]
    missing = [col for col in required if col not in df.columns]
    if missing:
        raise ValueError(f"SGNN input is missing configured columns: {missing}")
    if df[id_column].isna().any():
        raise ValueError(f"ID column {id_column!r} contains missing values.")
    if df[id_column].duplicated().any():
        dup = df.loc[df[id_column].duplicated(), id_column].head(10).tolist()
        raise ValueError(f"SGNN input must be one row per subject; duplicate IDs include: {dup}")
    if len(df) < 20:
        raise ValueError("SGNN V2.4 requires at least 20 subjects for the application runner.")
    for target in targets:
        numeric = pd.to_numeric(df[target], errors="coerce")
        if not np.isfinite(numeric).all():
            raise ValueError(f"Target {target!r} contains missing or non-finite values.")
        if float(numeric.std(ddof=1)) == 0.0:
            raise ValueError(f"Target {target!r} has zero variance.")


def _encode_categorical(
    df: pd.DataFrame,
    continuous: list[str],
    categorical: list[str],
) -> tuple[pd.DataFrame, pd.DataFrame, list[str]]:
    out = pd.DataFrame(index=df.index)
    mapping_rows: list[dict[str, Any]] = []
    binary_features: list[str] = []

    for col in continuous:
        x = pd.to_numeric(df[col], errors="coerce")
        if x.isna().any():
            raise ValueError(
                f"Continuous covariate {col!r} contains missing/non-numeric values. "
                "The frozen SGNN runner does not silently impute covariates."
            )
        if float(x.std(ddof=1)) == 0.0:
            raise ValueError(f"Continuous covariate {col!r} is constant.")
        out[col] = x.astype(float)
        mapping_rows.append({
            "ENCODED_FEATURE": col,
            "SOURCE_FEATURE": col,
            "FEATURE_KIND": "CONTINUOUS",
            "LEVEL": "",
            "REFERENCE_LEVEL": "",
        })

    for col in categorical:
        if df[col].isna().any():
            raise ValueError(
                f"Categorical covariate {col!r} contains missing values. "
                "Resolve missing categories explicitly before SGNN execution."
            )
        values = df[col].astype(str)
        levels = sorted(values.unique().tolist())
        if len(levels) < 2:
            raise ValueError(f"Categorical covariate {col!r} has fewer than two levels.")
        # K-1 treatment-style encoding avoids deterministic redundancy. For a
        # binary variable this gives one indicator, matching the validated SEX_MALE pattern.
        reference = levels[0]
        for level in levels[1:]:
            encoded = f"{col}__{_slug(level)}"
            if encoded in out.columns:
                raise ValueError(f"Encoded categorical name collision: {encoded}")
            out[encoded] = (values == level).astype(float)
            binary_features.append(encoded)
            mapping_rows.append({
                "ENCODED_FEATURE": encoded,
                "SOURCE_FEATURE": col,
                "FEATURE_KIND": "CATEGORICAL_INDICATOR",
                "LEVEL": level,
                "REFERENCE_LEVEL": reference,
            })

    return out, pd.DataFrame(mapping_rows), binary_features


def _make_null_features(
    X: pd.DataFrame,
    continuous: list[str],
    seed: int,
    permutation_anchor: str | None,
) -> tuple[pd.DataFrame, list[str], str]:
    rng = np.random.default_rng(seed)
    out = X.copy()
    n = len(out)
    nulls = ["NULL_NORMAL_1", "NULL_NORMAL_2", "NULL_BINARY_1", "NULL_PERMUTED_WT"]
    out["NULL_NORMAL_1"] = rng.normal(0.0, 1.0, n)
    out["NULL_NORMAL_2"] = rng.normal(0.0, 1.0, n)
    out["NULL_BINARY_1"] = rng.integers(0, 2, n).astype(float)

    anchor = permutation_anchor or (continuous[0] if continuous else None)
    if anchor is None:
        # No continuous covariate is available. Preserve the null concept by
        # permuting the first real encoded feature rather than inventing a value distribution.
        candidates = [c for c in X.columns if not c.startswith("NULL_")]
        if not candidates:
            raise ValueError("No real feature is available for the permuted null feature.")
        anchor = candidates[0]
    if anchor not in X.columns:
        raise ValueError(
            f"Configured SGNN permutation_anchor {anchor!r} is not an encoded feature. "
            f"Available features include: {list(X.columns)[:20]}"
        )
    out["NULL_PERMUTED_WT"] = rng.permutation(out[anchor].to_numpy())
    return out, nulls, anchor


def _interaction_audit(
    X: pd.DataFrame,
    binary_features: list[str],
    min_cell_count: int,
    include_null_binary: bool = True,
) -> tuple[list[tuple[str, str]], pd.DataFrame]:
    interaction_features = list(binary_features)
    if include_null_binary and "NULL_BINARY_1" in X.columns:
        interaction_features.append("NULL_BINARY_1")

    accepted: list[tuple[str, str]] = []
    rows: list[dict[str, Any]] = []
    for a, b in combinations(interaction_features, 2):
        av = X[a].round().astype(int)
        bv = X[b].round().astype(int)
        counts = {
            "N00": int(((av == 0) & (bv == 0)).sum()),
            "N01": int(((av == 0) & (bv == 1)).sum()),
            "N10": int(((av == 1) & (bv == 0)).sum()),
            "N11": int(((av == 1) & (bv == 1)).sum()),
        }
        distinct_cells = sum(v > 0 for v in counts.values())
        min_observed = min((v for v in counts.values() if v > 0), default=0)
        # The application prefilter only blocks structurally unusable pairs.
        # It is not a V2.4 evidence threshold.
        eligible = distinct_cells >= 3 and min_observed >= min_cell_count
        reason = "ELIGIBLE" if eligible else "SPARSE_OR_DEGENERATE"
        rows.append({
            "FEATURE_1": a,
            "FEATURE_2": b,
            **counts,
            "DISTINCT_CELLS": distinct_cells,
            "MIN_OBSERVED_CELL_COUNT": min_observed,
            "ELIGIBLE_FOR_V24_INTERACTION_SEARCH": eligible,
            "PREFILTER_REASON": reason,
        })
        if eligible:
            accepted.append((a, b))
    return accepted, pd.DataFrame(rows)


def prepare_input(cfg: dict[str, Any], input_path: Path, output_dir: Path) -> PreparedInput:
    df = pd.read_csv(input_path)
    id_column = str(cfg["input"]["id_column"])
    targets = [str(x) for x in cfg["ai"].get("targets", [])]
    continuous = [str(x) for x in cfg["ai"].get("continuous_covariates", [])]
    categorical = [str(x) for x in cfg["ai"].get("categorical_covariates", [])]
    real_source_features = [*continuous, *categorical]
    if not targets:
        raise ValueError("At least one ETA target must be configured for SGNN V2.4.")
    if not real_source_features:
        raise ValueError("At least one covariate must be configured for SGNN V2.4.")
    _validate_base_table(df, id_column, targets, real_source_features)

    X, feature_map, binary_features = _encode_categorical(df, continuous, categorical)
    seed = int(cfg.get("sgnn", {}).get("base_seed", 20260704))
    permutation_anchor = cfg.get("sgnn", {}).get("permutation_anchor") or None
    X, null_features, actual_anchor = _make_null_features(X, continuous, seed, permutation_anchor)

    min_cell_count = int(cfg.get("sgnn", {}).get("interaction_min_cell_count", 1))
    interaction_pairs, interaction_audit = _interaction_audit(
        X, binary_features, min_cell_count=min_cell_count, include_null_binary=True
    )

    assembled = pd.concat(
        [df[[id_column, *targets]].reset_index(drop=True), X.reset_index(drop=True)], axis=1
    )
    output_dir.mkdir(parents=True, exist_ok=True)
    assembled.to_csv(output_dir / "sgnn_v24_prepared_input.csv", index=False)
    feature_map.to_csv(output_dir / "sgnn_v24_feature_map.csv", index=False)
    interaction_audit.to_csv(output_dir / "sgnn_v24_interaction_prefilter_audit.csv", index=False)

    manifest = {
        "method": "SGNN V2.4 frozen application runner",
        "id_column": id_column,
        "targets": targets,
        "continuous_source_features": continuous,
        "categorical_source_features": categorical,
        "encoded_real_features": list(X.columns.difference(null_features, sort=False)),
        "binary_interaction_features": binary_features,
        "eligible_binary_interaction_pairs": [list(pair) for pair in interaction_pairs],
        "null_features": null_features,
        "permutation_anchor": actual_anchor,
        "application_prefilter": {
            "binary_x_binary_only": True,
            "interaction_min_cell_count": min_cell_count,
            "note": "Prefilter prevents structurally sparse/degenerate pairs; it is not a V2.4 evidence threshold.",
        },
        "frozen_method_contract": {
            "lambda_grid": [0.01, 0.025, 0.05, 0.1],
            "n_splits": 5,
            "n_repeats": 5,
            "network_seeds_per_fold": 3,
            "hidden_dim": 24,
            "dropout": 0.20,
            "gate_noise_sd": 0.20,
            "gate_init_probability": 0.88,
            "learning_rate": 0.005,
            "pruning_ramp_epochs": 100,
            "pruning_constant_epochs": 400,
            "population_resamples": 20,
            "population_fraction": 0.80,
            "population_stability_min": 0.70,
            "fixed_resample_lambda": 0.05,
            "target_positive_lambda_fraction_min": 0.75,
            "feature_top5_frequency_min": 0.50,
            "feature_median_rank_max": 5,
            "feature_run_null_max_exceedance_min": 0.50,
            "feature_lambda_top5_mean_min": 0.50,
        },
    }
    with (output_dir / "sgnn_v24_preparation_manifest.json").open("w", encoding="utf-8") as handle:
        json.dump(manifest, handle, indent=2)

    return PreparedInput(
        data=assembled,
        id_column=id_column,
        targets=targets,
        continuous_features=continuous,
        categorical_features=categorical,
        encoded_features=list(X.columns.difference(null_features, sort=False)),
        binary_features=binary_features,
        interaction_pairs=interaction_pairs,
        null_features=null_features,
        feature_map=feature_map,
    )


def _load_module(module_name: str, core_dir: Path):
    if str(core_dir) not in sys.path:
        sys.path.insert(0, str(core_dir))
    return __import__(module_name)


def _public_callables(module) -> list[tuple[str, Callable[..., Any], str]]:
    rows = []
    for name, obj in vars(module).items():
        if name.startswith("_") or not callable(obj):
            continue
        try:
            signature = str(inspect.signature(obj))
        except (TypeError, ValueError):
            signature = "(?)"
        rows.append((name, obj, signature))
    return rows


def inspect_frozen_core(core_dir: Path) -> dict[str, Any]:
    report: dict[str, Any] = {"core_dir": str(core_dir), "modules": {}}
    for module_name in FROZEN_MODULES:
        path = core_dir / f"{module_name}.py"
        if not path.exists():
            report["modules"][module_name] = {"exists": False, "callables": []}
            continue
        try:
            module = _load_module(module_name, core_dir)
            callables = [
                {"name": name, "signature": signature}
                for name, _obj, signature in _public_callables(module)
            ]
            report["modules"][module_name] = {"exists": True, "callables": callables}
        except Exception as exc:  # pragma: no cover - environment-specific imports
            report["modules"][module_name] = {
                "exists": True,
                "import_error": f"{type(exc).__name__}: {exc}",
                "callables": [],
            }
    return report


def _context(prepared: PreparedInput, cfg: dict[str, Any], output_dir: Path, run_mode: str) -> dict[str, Any]:
    real_features = prepared.encoded_features
    binary = prepared.binary_features
    pairs = prepared.interaction_pairs
    seed = int(cfg.get("sgnn", {}).get("base_seed", 20260704))
    values: dict[str, Any] = {
        "data": prepared.data,
        "df": prepared.data,
        "input_df": prepared.data,
        "sgnn_df": prepared.data,
        "targets": prepared.targets,
        "target_names": prepared.targets,
        "id_column": prepared.id_column,
        "id_col": prepared.id_column,
        "real_features": real_features,
        "features": real_features,
        "feature_names": real_features,
        "continuous_features": prepared.continuous_features,
        "categorical_features": prepared.categorical_features,
        "binary_features": binary,
        "interaction_features": binary,
        "interaction_pairs": pairs,
        "null_features": prepared.null_features,
        "output_dir": output_dir,
        "results_dir": output_dir,
        "table_dir": output_dir,
        "run_mode": run_mode,
        "mode": run_mode,
        "base_seed": seed,
        "seed": seed,
        "lambda_grid": [0.01, 0.025, 0.05, 0.1],
        "n_splits": 5,
        "n_repeats": 5,
        "network_seeds_per_fold": 3,
        "resume_from_checkpoints": bool(cfg.get("sgnn", {}).get("resume_from_checkpoints", True)),
        "config": cfg,
        "cfg": cfg,
    }
    return values


def _call_with_matching_signature(func: Callable[..., Any], context: dict[str, Any]) -> Any:
    signature = inspect.signature(func)
    kwargs: dict[str, Any] = {}
    missing: list[str] = []
    for name, param in signature.parameters.items():
        if param.kind in (inspect.Parameter.VAR_POSITIONAL, inspect.Parameter.VAR_KEYWORD):
            continue
        if name in context:
            kwargs[name] = context[name]
        elif param.default is inspect.Parameter.empty:
            missing.append(name)
    if missing:
        raise TypeError(f"Cannot supply required parameters {missing} for {func.__name__}{signature}")
    return func(**kwargs)


def _discover_entrypoint(module, explicit_name: str | None = None) -> Callable[..., Any]:
    public = {name: obj for name, obj, _sig in _public_callables(module)}
    if explicit_name:
        if explicit_name not in public:
            raise AttributeError(
                f"Configured entrypoint {explicit_name!r} was not found in module {module.__name__}. "
                f"Public callables: {sorted(public)}"
            )
        return public[explicit_name]
    for name in PREFERRED_ENTRYPOINTS:
        if name in public:
            return public[name]
    run_like = [name for name in public if name.lower().startswith("run")]
    if len(run_like) == 1:
        return public[run_like[0]]
    raise AttributeError(
        f"No unambiguous high-level entrypoint was found in {module.__name__}. "
        f"Set sgnn.entrypoints.{module.__name__} in project.yml after running --inspect-core. "
        f"Public callables: {sorted(public)}"
    )


def _run_core_stage(
    module_name: str,
    core_dir: Path,
    context: dict[str, Any],
    explicit_entrypoint: str | None,
) -> Any:
    module = _load_module(module_name, core_dir)
    func = _discover_entrypoint(module, explicit_entrypoint)
    print(f"[SGNN V2.4] {module_name}: calling {func.__name__}{inspect.signature(func)}", flush=True)
    return _call_with_matching_signature(func, context)


def _candidate_csvs(output_dir: Path) -> list[Path]:
    return sorted(output_dir.rglob("*.csv"), key=lambda p: ("final" not in p.name.lower(), len(str(p))))


def _normalize_v24_class(series: pd.Series) -> pd.Series:
    raw = series.astype(str).str.upper().str.strip()
    mapping = {
        "TRUE": "ROBUST",
        "1": "ROBUST",
        "SELECTED": "ROBUST",
        "STABLE": "ROBUST",
        "ROBUST": "ROBUST",
        "UNCERTAIN": "UNCERTAIN",
        "BORDERLINE": "UNCERTAIN",
        "FALSE": "NOT_SUPPORTED",
        "0": "NOT_SUPPORTED",
        "REJECTED": "NOT_SUPPORTED",
        "NOT_SUPPORTED": "NOT_SUPPORTED",
        "NOT SUPPORTED": "NOT_SUPPORTED",
    }
    return raw.map(mapping).fillna(raw)


def _standardize_existing_final(path: Path, output_dir: Path) -> Path | None:
    try:
        df = pd.read_csv(path)
    except Exception:
        return None
    cols = {c.upper(): c for c in df.columns}
    if "TARGET" not in cols or "FEATURE" not in cols:
        return None

    out = df.copy()
    if "FEATURE_TYPE" not in out.columns:
        out["FEATURE_TYPE"] = "MAIN"

    if "V24_CLASS" in out.columns:
        out["V24_CLASS"] = _normalize_v24_class(out["V24_CLASS"])
    elif "ROBUST" in out.columns:
        robust = out["ROBUST"].astype(bool)
        uncertain = out["UNCERTAIN"].astype(bool) if "UNCERTAIN" in out.columns else pd.Series(False, index=out.index)
        out["V24_CLASS"] = np.where(robust, "ROBUST", np.where(uncertain, "UNCERTAIN", "NOT_SUPPORTED"))
    elif "FINAL_SELECTED" in out.columns:
        out["V24_CLASS"] = np.where(out["FINAL_SELECTED"].astype(bool), "ROBUST", "NOT_SUPPORTED")
    elif "ELIGIBLE_FOR_CONSENSUS" in out.columns:
        out["V24_CLASS"] = np.where(out["ELIGIBLE_FOR_CONSENSUS"].astype(bool), "ROBUST", "NOT_SUPPORTED")
    else:
        return None

    out["FEATURE_TYPE"] = out["FEATURE_TYPE"].astype(str).str.upper()
    if "PARENT_1" not in out.columns:
        out["PARENT_1"] = ""
    if "PARENT_2" not in out.columns:
        out["PARENT_2"] = ""
    missing = [c for c in FINAL_REQUIRED_COLUMNS if c not in out.columns]
    if missing:
        return None

    dest = output_dir / "sgnn_v24_final_evidence.csv"
    out.to_csv(dest, index=False)
    return dest


def _finalize_output(output_dir: Path, returned: Any) -> Path:
    if isinstance(returned, pd.DataFrame):
        temp = output_dir / "_returned_v24_dataframe.csv"
        returned.to_csv(temp, index=False)
        standardized = _standardize_existing_final(temp, output_dir)
        if standardized:
            return standardized
    if isinstance(returned, dict):
        for key in ("final_evidence", "v24_final_evidence", "feature_evidence", "results"):
            value = returned.get(key)
            if isinstance(value, pd.DataFrame):
                temp = output_dir / f"_returned_{key}.csv"
                value.to_csv(temp, index=False)
                standardized = _standardize_existing_final(temp, output_dir)
                if standardized:
                    return standardized

    direct = output_dir / "sgnn_v24_final_evidence.csv"
    if direct.exists():
        standardized = _standardize_existing_final(direct, output_dir)
        if standardized:
            return standardized

    for path in _candidate_csvs(output_dir):
        standardized = _standardize_existing_final(path, output_dir)
        if standardized:
            print(f"[SGNN V2.4] standardized final evidence from {path}", flush=True)
            return standardized

    raise RuntimeError(
        "Frozen core execution completed, but the generic runner could not identify a final V2.4 evidence table. "
        "Run this script with --inspect-core and provide the callable signatures/output filenames so the thin bridge "
        "can be mapped without changing the frozen statistical method."
    )


def run_frozen_core(
    cfg: dict[str, Any],
    prepared: PreparedInput,
    core_dir: Path,
    output_dir: Path,
    run_mode: str,
) -> Path:
    required_files = [core_dir / f"{name}.py" for name in FROZEN_MODULES]
    missing = [str(p) for p in required_files if not p.exists()]
    if missing:
        raise FileNotFoundError(
            "Frozen SGNN V2.4 core directory is missing required modules:\n" + "\n".join(missing)
        )

    context = _context(prepared, cfg, output_dir, run_mode)
    entrypoints_cfg = cfg.get("sgnn", {}).get("entrypoints", {}) or {}

    # Prefer a high-level V2.4 orchestrator. This avoids duplicating the validated
    # V2.3.1 -> V2.3.2 -> V2.4 sequencing in the application wrapper.
    module_name = "sgnn_v24_core"
    explicit = entrypoints_cfg.get(module_name)
    result = _run_core_stage(module_name, core_dir, context, explicit)
    return _finalize_output(output_dir, result)


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Generic application runner for the frozen SGNN V2.4 method"
    )
    parser.add_argument("--config", required=True, help="Project YAML configuration")
    parser.add_argument("--input", default="", help="Override subject-level AI CSV")
    parser.add_argument("--output", required=True, help="SGNN stage output directory")
    parser.add_argument("--frozen-core-dir", default="", help="Override frozen SGNN V2.4 core directory")
    parser.add_argument("--run-mode", choices=("smoke", "full"), default="full")
    parser.add_argument("--prepare-only", action="store_true", help="Validate/encode data but do not call frozen core")
    parser.add_argument("--inspect-core", action="store_true", help="Print public frozen-core callable signatures and exit")
    args = parser.parse_args()

    config_path = Path(args.config).expanduser().resolve()
    cfg = _read_yaml(config_path)
    cfg_base = config_path.parent
    input_value = args.input or cfg.get("input", {}).get("subject_level_file", "")
    if not input_value:
        raise ValueError("No SGNN input CSV was supplied and input.subject_level_file is empty.")
    input_path = _resolve_path(input_value, cfg_base)
    output_dir = Path(args.output).expanduser().resolve()
    output_dir.mkdir(parents=True, exist_ok=True)

    core_value = args.frozen_core_dir or cfg.get("sgnn", {}).get("frozen_core_dir", "")
    core_dir = _resolve_path(core_value, cfg_base) if core_value else None

    if args.inspect_core:
        if core_dir is None:
            raise ValueError("Set sgnn.frozen_core_dir or pass --frozen-core-dir for --inspect-core.")
        report = inspect_frozen_core(core_dir)
        print(json.dumps(report, indent=2))
        return

    prepared = prepare_input(cfg, input_path, output_dir)
    print(
        f"[SGNN V2.4] prepared {len(prepared.data)} subjects, "
        f"{len(prepared.targets)} targets, {len(prepared.encoded_features)} encoded real features, "
        f"and {len(prepared.interaction_pairs)} eligible binary interaction pairs.",
        flush=True,
    )

    if args.prepare_only:
        print("[SGNN V2.4] prepare-only completed successfully.", flush=True)
        return

    if core_dir is None:
        raise ValueError(
            "SGNN V2.4 frozen core directory is not configured. Set sgnn.frozen_core_dir in project.yml."
        )
    final = run_frozen_core(cfg, prepared, core_dir, output_dir, args.run_mode)
    print(f"[SGNN V2.4] final evidence: {final}", flush=True)


if __name__ == "__main__":
    main()
