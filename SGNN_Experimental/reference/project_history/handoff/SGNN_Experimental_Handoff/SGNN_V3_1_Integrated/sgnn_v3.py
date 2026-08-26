#!/usr/bin/env python3
"""SGNN V3 integrated production runner.

V3 consolidates the validated SGNN V2.2 -> V2.3.1 -> V2.3.2 -> V2.4
scientific workflow behind one application-facing command. It keeps the frozen
training architecture/thresholds in full mode while replacing scenario-specific
notebook plumbing with generic project configuration.

V3 is a new implementation version and should be revalidated on the frozen
oracle suite before being described as validated in production.
"""
from __future__ import annotations

import argparse
import multiprocessing as mp
from concurrent.futures import ProcessPoolExecutor
import json
import math
import os
import random
from dataclasses import asdict, dataclass, replace
from itertools import combinations, repeat
from pathlib import Path
from typing import Any, Iterable, Sequence

import numpy as np
import pandas as pd
import torch
import yaml
from sklearn.metrics import mean_absolute_error, mean_squared_error, r2_score
from sklearn.model_selection import KFold, RepeatedKFold, StratifiedKFold, train_test_split

from sgnn_v22_frozen_core import SGNNV22Config, train_sgnn_v22
from sgnn_v3_interaction_core import (
    SGNNV23Config,
    SGNNV231ConditionalConfig,
    train_conditional_sgnn_v231,
    train_sgnn_v23,
)

VERSION = "3.1.0-dev"
NULL_FEATURES = [
    "NULL_NORMAL_1",
    "NULL_NORMAL_2",
    "NULL_BINARY_1",
    "NULL_PERMUTED_REFERENCE",
]


@dataclass(frozen=True)
class PreparedData:
    source: pd.DataFrame
    id_column: str
    model_frame: pd.DataFrame
    X: pd.DataFrame
    targets: tuple[str, ...]
    real_features: tuple[str, ...]
    continuous_features: tuple[str, ...]
    binary_features: tuple[str, ...]
    null_features: tuple[str, ...]
    feature_map: pd.DataFrame
    interaction_pairs: tuple[tuple[str, str], ...]
    real_interaction_pairs: tuple[tuple[str, str], ...]
    null_interaction_pairs: tuple[tuple[str, str], ...]
    interaction_audit: pd.DataFrame
    strata: pd.Series | None


@dataclass(frozen=True)
class V3RunConfig:
    base_seed: int
    population_resample_seed_base: int
    population_network_seed_base: int
    n_splits: int
    n_repeats: int
    network_seeds_per_fold: int
    lambda_grid: tuple[float, ...]
    main_config: SGNNV22Config
    interaction_config_base: dict[str, Any]
    conditional_config: SGNNV231ConditionalConfig
    n_resamples: int
    subject_fraction: float
    population_n_folds: int
    population_workers: int
    fixed_lambda: float
    main_resample_stability_min: float
    interaction_resample_stability_min: float
    within_main_top5_min: float
    within_main_null_exceed_min: float
    within_interaction_top5_min: float
    within_interaction_null_exceed_min: float
    within_interaction_positive_fold_fraction_min: float
    median_rank_max: float
    min_interaction_cell_count: int


def _config_for_mode(run_mode: str, base_seed: int, min_cell_count: int) -> V3RunConfig:
    if run_mode == "full":
        return V3RunConfig(
            base_seed=base_seed,
            population_resample_seed_base=20263200,
            population_network_seed_base=20263300,
            n_splits=5,
            n_repeats=5,
            network_seeds_per_fold=3,
            lambda_grid=(0.01, 0.025, 0.05, 0.10),
            main_config=SGNNV22Config(
                hidden_dim=24,
                dropout=0.20,
                gate_noise_sd=0.20,
                gate_init_probability=0.88,
                learning_rate=0.005,
                predictor_max_epochs=1200,
                predictor_patience=120,
                min_delta=1e-6,
                inner_validation_fraction=0.20,
                pruning_ramp_epochs=100,
                pruning_constant_epochs=400,
            ),
            interaction_config_base=dict(
                hidden_dim=24,
                dropout=0.20,
                gate_noise_sd=0.20,
                gate_init_probability=0.88,
                interaction_gate_init_probability=0.88,
                interaction_penalty_weight=1.0,
                learning_rate=0.005,
                predictor_max_epochs=1200,
                predictor_patience=120,
                min_delta=1e-6,
                inner_validation_fraction=0.20,
                pruning_ramp_epochs=100,
                pruning_constant_epochs=400,
            ),
            conditional_config=SGNNV231ConditionalConfig(
                hidden_dim=24,
                dropout=0.20,
                gate_noise_sd=0.20,
                gate_init_probability=0.88,
                learning_rate=0.005,
                predictor_max_epochs=1200,
                predictor_patience=120,
                min_delta=1e-6,
                inner_validation_fraction=0.20,
                pruning_ramp_epochs=100,
                pruning_constant_epochs=400,
            ),
            n_resamples=20,
            subject_fraction=0.80,
            population_n_folds=5,
            population_workers=1,
            fixed_lambda=0.05,
            main_resample_stability_min=0.70,
            interaction_resample_stability_min=0.70,
            within_main_top5_min=0.60,
            within_main_null_exceed_min=0.60,
            within_interaction_top5_min=0.60,
            within_interaction_null_exceed_min=0.60,
            within_interaction_positive_fold_fraction_min=0.80,
            median_rank_max=5.0,
            min_interaction_cell_count=min_cell_count,
        )
    if run_mode != "smoke":
        raise ValueError("run_mode must be 'full' or 'smoke'")
    return V3RunConfig(
        base_seed=base_seed,
        population_resample_seed_base=20263200,
        population_network_seed_base=20263300,
        n_splits=2,
        n_repeats=1,
        network_seeds_per_fold=1,
        lambda_grid=(0.05,),
        main_config=SGNNV22Config(
            hidden_dim=24,
            dropout=0.20,
            gate_noise_sd=0.20,
            gate_init_probability=0.88,
            learning_rate=0.005,
            predictor_max_epochs=30,
            predictor_patience=8,
            min_delta=1e-6,
            inner_validation_fraction=0.20,
            pruning_ramp_epochs=3,
            pruning_constant_epochs=5,
        ),
        interaction_config_base=dict(
            hidden_dim=24,
            dropout=0.20,
            gate_noise_sd=0.20,
            gate_init_probability=0.88,
            interaction_gate_init_probability=0.88,
            interaction_penalty_weight=1.0,
            learning_rate=0.005,
            predictor_max_epochs=30,
            predictor_patience=8,
            min_delta=1e-6,
            inner_validation_fraction=0.20,
            pruning_ramp_epochs=3,
            pruning_constant_epochs=5,
        ),
        conditional_config=SGNNV231ConditionalConfig(
            hidden_dim=24,
            dropout=0.20,
            gate_noise_sd=0.20,
            gate_init_probability=0.88,
            learning_rate=0.005,
            predictor_max_epochs=30,
            predictor_patience=8,
            min_delta=1e-6,
            inner_validation_fraction=0.20,
            pruning_ramp_epochs=3,
            pruning_constant_epochs=5,
        ),
        n_resamples=2,
        subject_fraction=0.80,
        population_n_folds=2,
        population_workers=1,
        fixed_lambda=0.05,
        main_resample_stability_min=0.50,
        interaction_resample_stability_min=0.50,
        within_main_top5_min=0.50,
        within_main_null_exceed_min=0.50,
        within_interaction_top5_min=0.50,
        within_interaction_null_exceed_min=0.50,
        within_interaction_positive_fold_fraction_min=0.50,
        median_rank_max=5.0,
        min_interaction_cell_count=1,
    )


def _read_yaml(path: Path) -> dict[str, Any]:
    with path.open("r", encoding="utf-8") as handle:
        value = yaml.safe_load(handle) or {}
    if not isinstance(value, dict):
        raise ValueError("Project YAML must contain a mapping at the top level.")
    return value


def _resolve_path(value: str, base: Path) -> Path:
    path = Path(str(value)).expanduser()
    return path.resolve() if path.is_absolute() else (base / path).resolve()


def _safe_name(value: Any) -> str:
    text = str(value).strip()
    cleaned = "".join(ch if ch.isalnum() else "_" for ch in text)
    cleaned = "_".join(part for part in cleaned.split("_") if part)
    return cleaned or "LEVEL"


def _is_binary_series(series: pd.Series) -> bool:
    values = set(pd.to_numeric(series, errors="coerce").dropna().unique().tolist())
    return bool(values) and values.issubset({0, 1, 0.0, 1.0})


def _interaction_name(pair: tuple[str, str]) -> str:
    return f"{pair[0]}__X__{pair[1]}"


def _interaction_parents(name: str) -> tuple[str, str]:
    parts = name.split("__X__")
    if len(parts) != 2:
        raise ValueError(f"Invalid interaction name: {name}")
    return parts[0], parts[1]


def _cell_counts(x: pd.Series, y: pd.Series) -> dict[str, int]:
    x = x.astype(int)
    y = y.astype(int)
    return {
        "N00": int(((x == 0) & (y == 0)).sum()),
        "N01": int(((x == 0) & (y == 1)).sum()),
        "N10": int(((x == 1) & (y == 0)).sum()),
        "N11": int(((x == 1) & (y == 1)).sum()),
    }


def prepare_data(cfg: dict[str, Any], config_path: Path, output_dir: Path, input_override: str = "") -> PreparedData:
    input_cfg = cfg.get("input", {}) or {}
    ai_cfg = cfg.get("ai", {}) or {}
    sgnn_cfg = cfg.get("sgnn", {}) or {}

    input_value = input_override or input_cfg.get("subject_level_file", "")
    if not input_value:
        raise ValueError("input.subject_level_file is required")
    input_path = _resolve_path(str(input_value), config_path.parent)
    if not input_path.exists():
        raise FileNotFoundError(input_path)

    id_col = str(input_cfg.get("id_column", "ID"))
    targets = tuple(str(x) for x in ai_cfg.get("targets", []))
    continuous = tuple(str(x) for x in ai_cfg.get("continuous_covariates", []))
    categorical = tuple(str(x) for x in ai_cfg.get("categorical_covariates", []))
    unscaled_numeric = tuple(str(x) for x in ai_cfg.get("unscaled_numeric_covariates", []))
    excluded = set(str(x) for x in ai_cfg.get("excluded_columns", []))
    stratify_by = tuple(str(x) for x in sgnn_cfg.get("population_stratify_by", []))
    interaction_covariates = tuple(str(x) for x in sgnn_cfg.get("interaction_covariates", []))
    permuted_null_source = str(sgnn_cfg.get("permuted_null_source", "") or "").strip()
    min_cell_count = int(sgnn_cfg.get("min_interaction_cell_count", 2))

    if not targets:
        raise ValueError("ai.targets cannot be empty")
    if not continuous and not categorical and not unscaled_numeric:
        raise ValueError("At least one continuous, categorical, or unscaled numeric covariate is required")

    overlap = (set(continuous) & set(categorical)) | (set(continuous) & set(unscaled_numeric)) | (set(categorical) & set(unscaled_numeric))
    if overlap:
        raise ValueError(f"Covariates cannot appear in more than one feature-role list: {sorted(overlap)}")

    source = pd.read_csv(input_path)
    required = {id_col, *targets, *continuous, *categorical, *unscaled_numeric, *stratify_by}
    missing = sorted(required - set(source.columns))
    if missing:
        raise KeyError(f"Missing required columns: {missing}")
    if source[id_col].isna().any():
        raise ValueError("Subject IDs cannot be missing")
    if source[id_col].duplicated().any():
        dup = source.loc[source[id_col].duplicated(keep=False), id_col].head(10).tolist()
        raise ValueError(f"Input must contain one row per subject. Duplicate IDs include: {dup}")

    model_fields = list(targets) + list(continuous) + list(categorical) + list(unscaled_numeric)
    if source[model_fields].isna().any().any():
        missing_counts = source[model_fields].isna().sum()
        missing_counts = missing_counts[missing_counts > 0].to_dict()
        raise ValueError(
            "SGNN V3 does not silently impute missing target/covariate values. "
            f"Missing counts: {missing_counts}"
        )

    frame = pd.DataFrame(index=source.index)
    frame[id_col] = source[id_col].values
    for target in targets:
        frame[target] = pd.to_numeric(source[target], errors="raise").astype(float)

    X = pd.DataFrame(index=source.index)
    feature_rows: list[dict[str, Any]] = []
    continuous_encoded: list[str] = []
    binary_encoded: list[str] = []

    for name in continuous:
        if name in excluded:
            continue
        X[name] = pd.to_numeric(source[name], errors="raise").astype(float)
        continuous_encoded.append(name)
        feature_rows.append({
            "ENCODED_FEATURE": name,
            "SOURCE_FEATURE": name,
            "FEATURE_KIND": "CONTINUOUS",
            "LEVEL": "",
            "REFERENCE_LEVEL": "",
        })

    for name in unscaled_numeric:
        if name in excluded:
            continue
        X[name] = pd.to_numeric(source[name], errors="raise").astype(float)
        feature_rows.append({
            "ENCODED_FEATURE": name,
            "SOURCE_FEATURE": name,
            "FEATURE_KIND": "NUMERIC_UNSCALED",
            "LEVEL": "",
            "REFERENCE_LEVEL": "",
        })

    for name in categorical:
        if name in excluded:
            continue
        raw = source[name]
        levels = sorted(raw.astype(str).unique().tolist())
        if len(levels) < 2:
            raise ValueError(f"Categorical covariate {name!r} has fewer than two levels")
        reference = levels[0]
        for level in levels[1:]:
            encoded = f"{name}__{_safe_name(level)}"
            if encoded in X.columns:
                raise ValueError(f"Encoded feature collision: {encoded}")
            X[encoded] = (raw.astype(str) == level).astype(int)
            binary_encoded.append(encoded)
            feature_rows.append({
                "ENCODED_FEATURE": encoded,
                "SOURCE_FEATURE": name,
                "FEATURE_KIND": "CATEGORICAL_INDICATOR",
                "LEVEL": level,
                "REFERENCE_LEVEL": reference,
            })

    if not X.shape[1]:
        raise ValueError("No usable covariates remain after exclusions")
    if X.isna().any().any():
        raise ValueError("Missing values remain after feature encoding")
    if not np.isfinite(X.to_numpy(dtype=float)).all():
        raise ValueError("Non-finite numeric covariate values were found after feature encoding")
    if not np.isfinite(frame[list(targets)].to_numpy(dtype=float)).all():
        raise ValueError("Non-finite target values were found")

    real_features = list(X.columns)
    rng = np.random.default_rng(int(sgnn_cfg.get("null_seed", 20260704)))
    X["NULL_NORMAL_1"] = rng.normal(size=len(X))
    X["NULL_NORMAL_2"] = rng.normal(size=len(X))
    X["NULL_BINARY_1"] = rng.binomial(1, 0.5, size=len(X))
    if permuted_null_source:
        if permuted_null_source in X.columns:
            reference_feature = permuted_null_source
        else:
            matches = [r["ENCODED_FEATURE"] for r in feature_rows if r["SOURCE_FEATURE"] == permuted_null_source]
            if len(matches) != 1:
                raise ValueError(
                    f"sgnn.permuted_null_source={permuted_null_source!r} must resolve to exactly one encoded feature"
                )
            reference_feature = matches[0]
    elif "WT" in X.columns:
        reference_feature = "WT"
    else:
        reference_feature = continuous_encoded[0] if continuous_encoded else real_features[0]
    X["NULL_PERMUTED_REFERENCE"] = rng.permutation(X[reference_feature].to_numpy())

    continuous_all = list(continuous_encoded) + [
        "NULL_NORMAL_1", "NULL_NORMAL_2", "NULL_PERMUTED_REFERENCE"
    ]

    feature_map = pd.DataFrame(feature_rows)
    source_map = dict(zip(feature_map["ENCODED_FEATURE"], feature_map["SOURCE_FEATURE"]))

    if interaction_covariates:
        unknown_interaction_sources = sorted(set(interaction_covariates) - set(categorical))
        if unknown_interaction_sources:
            raise ValueError(
                "sgnn.interaction_covariates must name categorical source covariates. "
                f"Unknown/not-categorical: {unknown_interaction_sources}"
            )
        interaction_binary_encoded = [
            r["ENCODED_FEATURE"] for r in feature_rows
            if r["FEATURE_KIND"] == "CATEGORICAL_INDICATOR"
            and r["SOURCE_FEATURE"] in set(interaction_covariates)
        ]
    else:
        interaction_binary_encoded = list(binary_encoded)

    real_pairs: list[tuple[str, str]] = []
    null_pairs: list[tuple[str, str]] = []
    audit_rows: list[dict[str, Any]] = []
    for left, right in combinations(interaction_binary_encoded, 2):
        counts = _cell_counts(X[left], X[right])
        same_source = source_map.get(left) == source_map.get(right)
        min_count = min(counts.values())
        eligible = (not same_source) and all(v > 0 for v in counts.values()) and min_count >= min_cell_count
        reason = "ELIGIBLE" if eligible else (
            "SAME_SOURCE_INDICATORS" if same_source else
            "INCOMPLETE_2X2_CELLS" if not all(v > 0 for v in counts.values()) else
            "SPARSE_2X2_CELLS"
        )
        audit_rows.append({
            "FEATURE_1": left,
            "FEATURE_2": right,
            **counts,
            "MIN_OBSERVED_CELL_COUNT": min_count,
            "PAIR_KIND": "REAL_REAL",
            "ELIGIBLE_FOR_V3_INTERACTION_SEARCH": bool(eligible),
            "PREFILTER_REASON": reason,
        })
        if eligible:
            real_pairs.append((left, right))

    for left in interaction_binary_encoded:
        right = "NULL_BINARY_1"
        counts = _cell_counts(X[left], X[right])
        min_count = min(counts.values())
        eligible = all(v > 0 for v in counts.values())
        audit_rows.append({
            "FEATURE_1": left,
            "FEATURE_2": right,
            **counts,
            "MIN_OBSERVED_CELL_COUNT": min_count,
            "PAIR_KIND": "NULL_CALIBRATION",
            "ELIGIBLE_FOR_V3_INTERACTION_SEARCH": bool(eligible),
            "PREFILTER_REASON": "ELIGIBLE" if eligible else "INCOMPLETE_2X2_CELLS",
        })
        if eligible:
            null_pairs.append((left, right))

    interaction_pairs = tuple(real_pairs + null_pairs)
    interaction_audit_columns = [
        "FEATURE_1", "FEATURE_2", "N00", "N01", "N10", "N11",
        "MIN_OBSERVED_CELL_COUNT", "PAIR_KIND",
        "ELIGIBLE_FOR_V3_INTERACTION_SEARCH", "PREFILTER_REASON",
    ]
    interaction_audit = pd.DataFrame(audit_rows, columns=interaction_audit_columns)
    if real_pairs and not null_pairs:
        raise ValueError(
            "Real binary interaction candidates exist but no artificial-null calibration "
            "interaction has a complete 2x2 table. SGNN V3 will not run interaction "
            "selection without a null interaction reference."
        )

    strata = None
    if stratify_by:
        strata = source[list(stratify_by)].astype(str).agg("|".join, axis=1)
        frame["__V3_STRATUM__"] = strata.values

    for column in X.columns:
        frame[column] = X[column].values

    output_dir.mkdir(parents=True, exist_ok=True)
    feature_map.to_csv(output_dir / "sgnn_v3_feature_map.csv", index=False)
    interaction_audit.to_csv(output_dir / "sgnn_v3_interaction_prefilter_audit.csv", index=False)
    prepared_export = pd.concat([frame[[id_col] + list(targets)], X], axis=1)
    prepared_export.to_csv(output_dir / "sgnn_v3_prepared_input.csv", index=False)

    manifest = {
        "method": "SGNN V3 integrated production runner",
        "version": VERSION,
        "input_file": str(input_path),
        "n_subjects": int(len(source)),
        "targets": list(targets),
        "real_features": real_features,
        "continuous_encoded_features": continuous_encoded,
        "binary_encoded_features": binary_encoded,
        "unscaled_numeric_features": [x for x in unscaled_numeric if x not in excluded],
        "interaction_eligible_encoded_features": interaction_binary_encoded,
        "interaction_covariates": list(interaction_covariates),
        "permuted_null_source": reference_feature,
        "null_features": NULL_FEATURES,
        "n_real_interaction_pairs": len(real_pairs),
        "n_null_calibration_pairs": len(null_pairs),
        "population_stratify_by": list(stratify_by),
        "method_status": (
            "V3 integrates validated V2.2-V2.4 rules with generic application plumbing; "
            "revalidation against the frozen oracle suite is required before claiming V3 validation."
        ),
    }
    (output_dir / "sgnn_v3_preparation_manifest.json").write_text(
        json.dumps(manifest, indent=2), encoding="utf-8"
    )

    return PreparedData(
        source=source.reset_index(drop=True),
        id_column=id_col,
        model_frame=frame.reset_index(drop=True),
        X=X.reset_index(drop=True).astype(float),
        targets=targets,
        real_features=tuple(real_features),
        continuous_features=tuple(continuous_all),
        binary_features=tuple(binary_encoded),
        null_features=tuple(NULL_FEATURES),
        feature_map=feature_map,
        interaction_pairs=interaction_pairs,
        real_interaction_pairs=tuple(real_pairs),
        null_interaction_pairs=tuple(null_pairs),
        interaction_audit=interaction_audit,
        strata=strata.reset_index(drop=True) if strata is not None else None,
    )


def _rank_desc(values: Sequence[float]) -> np.ndarray:
    # V2.2/V2.3.1 discovery notebooks used dense ranks.
    return pd.Series(np.asarray(values, dtype=float)).rank(method="dense", ascending=False).to_numpy(dtype=float)


def _rank_desc_population(values: Sequence[float]) -> np.ndarray:
    # Frozen V2.3.2/V2.4 population cores used method="min".
    return pd.Series(np.asarray(values, dtype=float)).rank(method="min", ascending=False).to_numpy(dtype=float)


def _metrics(y_true: Sequence[float], y_pred: Sequence[float]) -> dict[str, float]:
    y_true = np.asarray(y_true, dtype=float)
    y_pred = np.asarray(y_pred, dtype=float)
    return {
        "RMSE": float(np.sqrt(mean_squared_error(y_true, y_pred))),
        "MAE": float(mean_absolute_error(y_true, y_pred)),
        "R2": float(r2_score(y_true, y_pred)),
    }


def _interaction_config(run_cfg: V3RunConfig, pairs: Sequence[tuple[str, str]]) -> SGNNV23Config:
    parents = sorted({x for pair in pairs for x in pair})
    return SGNNV23Config(
        **run_cfg.interaction_config_base,
        interaction_features=tuple(parents),
        interaction_pairs=tuple(tuple(x) for x in pairs),
    )


def _summarize_feature_stability(gates: pd.DataFrame, null_features: Sequence[str]) -> pd.DataFrame:
    if gates.empty:
        return pd.DataFrame()
    run_cols = ["TARGET", "REPEAT", "FOLD", "LAMBDA_GATE", "INIT_INDEX", "SEED"]
    null_ref = (
        gates.loc[gates["FEATURE"].isin(null_features)]
        .groupby(run_cols, as_index=False)
        .agg(RUN_NULL_MAX_GATE=("GATE_SCORE", "max"))
    )
    out = gates.merge(null_ref, on=run_cols, how="left", validate="many_to_one")
    if out["RUN_NULL_MAX_GATE"].isna().any():
        raise RuntimeError("At least one feature-selection run is missing an artificial-null reference")
    out["EXCEEDS_RUN_NULL_MAX"] = out["GATE_SCORE"] > out["RUN_NULL_MAX_GATE"]
    stability = (
        out.groupby(["TARGET", "FEATURE"], as_index=False)
        .agg(
            MEAN_GATE_SCORE=("GATE_SCORE", "mean"),
            SD_GATE_SCORE=("GATE_SCORE", "std"),
            MEDIAN_RANK=("RANK", "median"),
            TOP5_FREQUENCY=("RANK", lambda x: float(np.mean(np.asarray(x) <= 5))),
            RUN_NULL_MAX_EXCEEDANCE_FREQUENCY=("EXCEEDS_RUN_NULL_MAX", "mean"),
        )
    )
    lambda_summary = (
        out.groupby(["TARGET", "FEATURE", "LAMBDA_GATE"], as_index=False)
        .agg(LAMBDA_TOP5_FREQUENCY=("RANK", lambda x: float(np.mean(np.asarray(x) <= 5))) )
    )
    lambda_consistency = (
        lambda_summary.groupby(["TARGET", "FEATURE"], as_index=False)
        .agg(LAMBDA_TOP5_MEAN=("LAMBDA_TOP5_FREQUENCY", "mean"))
    )
    stability = stability.merge(lambda_consistency, on=["TARGET", "FEATURE"], how="left")
    stability["IS_NULL_FEATURE"] = stability["FEATURE"].isin(null_features)
    stability["FEATURE_STABLE"] = (
        ~stability["IS_NULL_FEATURE"].astype(bool)
        & (stability["TOP5_FREQUENCY"] >= 0.50)
        & (stability["MEDIAN_RANK"] <= 5)
        & (stability["RUN_NULL_MAX_EXCEEDANCE_FREQUENCY"] >= 0.50)
        & (stability["LAMBDA_TOP5_MEAN"] >= 0.50)
    )
    return stability


def _target_signal(predictions: pd.DataFrame, targets: Sequence[str], lambda_grid: Sequence[float]) -> pd.DataFrame:
    rows: list[dict[str, Any]] = []
    for target in targets:
        td = predictions.loc[predictions["TARGET"].eq(target)].copy()
        if td.empty:
            rows.append({"TARGET": target, "POOLED_R2_OVERALL": np.nan, "POOLED_R2_LAMBDA_MEDIAN": np.nan,
                         "POSITIVE_R2_LAMBDA_FRACTION": 0.0, "TARGET_HAS_PREDICTIVE_SIGNAL": False})
            continue
        pooled = td.groupby("ID", as_index=False).agg(OBSERVED=("OBSERVED", "first"), PREDICTED=("PREDICTED", "mean"))
        overall_r2 = float(r2_score(pooled["OBSERVED"], pooled["PREDICTED"]))
        r2s = []
        for lam in lambda_grid:
            ld = td.loc[np.isclose(td["LAMBDA_GATE"].astype(float), float(lam))]
            lp = ld.groupby("ID", as_index=False).agg(OBSERVED=("OBSERVED", "first"), PREDICTED=("PREDICTED", "mean"))
            r2s.append(float(r2_score(lp["OBSERVED"], lp["PREDICTED"])))
        median_r2 = float(np.median(r2s))
        positive_fraction = float(np.mean(np.asarray(r2s) > 0))
        signal = overall_r2 > 0 and median_r2 > 0 and positive_fraction >= 0.75
        rows.append({
            "TARGET": target,
            "POOLED_R2_OVERALL": overall_r2,
            "POOLED_R2_LAMBDA_MIN": float(np.min(r2s)),
            "POOLED_R2_LAMBDA_MEDIAN": median_r2,
            "POOLED_R2_LAMBDA_MAX": float(np.max(r2s)),
            "POSITIVE_R2_LAMBDA_FRACTION": positive_fraction,
            "TARGET_HAS_PREDICTIVE_SIGNAL": bool(signal),
        })
    return pd.DataFrame(rows)


def _run_stage1_main(prepared: PreparedData, run_cfg: V3RunConfig, device: str, output_dir: Path):
    cv = RepeatedKFold(n_splits=run_cfg.n_splits, n_repeats=run_cfg.n_repeats, random_state=run_cfg.base_seed)
    gates, preds, perf = [], [], []
    total = len(prepared.targets) * run_cfg.n_splits * run_cfg.n_repeats * len(run_cfg.lambda_grid) * run_cfg.network_seeds_per_fold
    done = 0
    for target in prepared.targets:
        y = prepared.model_frame[target].astype(float)
        for split_number, (train_idx, test_idx) in enumerate(cv.split(prepared.X), start=1):
            repeat = ((split_number - 1) // run_cfg.n_splits) + 1
            fold = ((split_number - 1) % run_cfg.n_splits) + 1
            X_train = prepared.X.iloc[train_idx].reset_index(drop=True)
            X_test = prepared.X.iloc[test_idx].reset_index(drop=True)
            y_train = y.iloc[train_idx].reset_index(drop=True)
            y_test = y.iloc[test_idx].reset_index(drop=True)
            for lam in run_cfg.lambda_grid:
                for init0 in range(run_cfg.network_seeds_per_fold):
                    seed = run_cfg.base_seed + split_number * 1000 + int(lam * 10000) + init0
                    fit = train_sgnn_v22(X_train, y_train, X_test, y_test, prepared.continuous_features,
                                         seed, lam, run_cfg.main_config, device=device)
                    ranks = _rank_desc(fit["gate_scores"])
                    for feature, score, rank in zip(prepared.X.columns, fit["gate_scores"], ranks):
                        gates.append({"TARGET": target, "REPEAT": repeat, "FOLD": fold, "LAMBDA_GATE": lam,
                                      "INIT_INDEX": init0 + 1, "SEED": seed, "FEATURE": feature,
                                      "GATE_SCORE": float(score), "RANK": float(rank)})
                    ids = prepared.source.iloc[test_idx][prepared.id_column].tolist()
                    for sid, obs, pred in zip(ids, y_test, fit["predictions"]):
                        preds.append({"TARGET": target, "REPEAT": repeat, "FOLD": fold, "LAMBDA_GATE": lam,
                                      "INIT_INDEX": init0 + 1, "ID": sid, "OBSERVED": float(obs), "PREDICTED": float(pred)})
                    perf.append({"TARGET": target, "REPEAT": repeat, "FOLD": fold, "LAMBDA_GATE": lam,
                                 "INIT_INDEX": init0 + 1, "SEED": seed, **fit["metrics"]})
                    done += 1
                    print(f"[SGNN V3] Stage 1 main {done}/{total}", flush=True)
    gates_df, preds_df, perf_df = pd.DataFrame(gates), pd.DataFrame(preds), pd.DataFrame(perf)
    gates_df.to_csv(output_dir / "v3_stage1_main_gate_runs.csv", index=False)
    preds_df.to_csv(output_dir / "v3_stage1_main_predictions.csv", index=False)
    perf_df.to_csv(output_dir / "v3_stage1_main_performance.csv", index=False)
    stability = _summarize_feature_stability(gates_df, prepared.null_features)
    stability.to_csv(output_dir / "v3_stage1_main_stability.csv", index=False)
    return stability, preds_df


def _run_stage2_interactions(prepared: PreparedData, run_cfg: V3RunConfig, device: str, output_dir: Path):
    if not prepared.interaction_pairs:
        return pd.DataFrame(), pd.DataFrame(), pd.DataFrame()
    cfg = _interaction_config(run_cfg, prepared.interaction_pairs)
    cv = RepeatedKFold(n_splits=run_cfg.n_splits, n_repeats=run_cfg.n_repeats, random_state=run_cfg.base_seed)
    gates, preds, ablations = [], [], []
    total = len(prepared.targets) * run_cfg.n_splits * run_cfg.n_repeats * len(run_cfg.lambda_grid) * run_cfg.network_seeds_per_fold
    done = 0
    for target in prepared.targets:
        y = prepared.model_frame[target].astype(float)
        for split_number, (train_idx, test_idx) in enumerate(cv.split(prepared.X), start=1):
            repeat = ((split_number - 1) // run_cfg.n_splits) + 1
            fold = ((split_number - 1) % run_cfg.n_splits) + 1
            X_train = prepared.X.iloc[train_idx].reset_index(drop=True)
            X_test = prepared.X.iloc[test_idx].reset_index(drop=True)
            y_train = y.iloc[train_idx].reset_index(drop=True)
            y_test = y.iloc[test_idx].reset_index(drop=True)
            ids = prepared.source.iloc[test_idx][prepared.id_column].tolist()
            for lam in run_cfg.lambda_grid:
                for init0 in range(run_cfg.network_seeds_per_fold):
                    seed = run_cfg.base_seed + split_number * 1000 + int(lam * 10000) + init0
                    fit = train_sgnn_v23(X_train, y_train, X_test, y_test, prepared.continuous_features,
                                         seed, lam, cfg, device=device)
                    names = list(fit["interaction_names"])
                    scores = np.asarray(fit["interaction_gate_scores"], dtype=float)
                    ranks = _rank_desc(scores) if len(scores) else np.asarray([])
                    null_names = {_interaction_name(p) for p in prepared.null_interaction_pairs}
                    null_scores = [score for name, score in zip(names, scores) if name in null_names]
                    null_max = float(max(null_scores)) if null_scores else np.nan
                    for name, score, rank in zip(names, scores, ranks):
                        gates.append({"TARGET": target, "REPEAT": repeat, "FOLD": fold, "LAMBDA_GATE": lam,
                                      "INIT_INDEX": init0 + 1, "SEED": seed, "INTERACTION": name,
                                      "INTERACTION_GATE_SCORE": float(score), "RANK": float(rank),
                                      "IS_NULL_INTERACTION": name in null_names,
                                      "RUN_NULL_INTERACTION_MAX": null_max,
                                      "EXCEEDS_RUN_NULL_MAX": bool(np.isfinite(null_max) and score > null_max)})
                    for sid, obs, pred in zip(ids, y_test, fit["predictions"]):
                        preds.append({"TARGET": target, "REPEAT": repeat, "FOLD": fold, "LAMBDA_GATE": lam,
                                      "INIT_INDEX": init0 + 1, "ID": sid, "OBSERVED": float(obs), "PREDICTED": float(pred)})
                    for name, apred in fit["interaction_ablation_predictions"].items():
                        for sid, obs, full_pred, abl_pred in zip(ids, y_test, fit["predictions"], apred):
                            ablations.append({"TARGET": target, "REPEAT": repeat, "FOLD": fold, "LAMBDA_GATE": lam,
                                              "INIT_INDEX": init0 + 1, "ID": sid, "INTERACTION": name,
                                              "OBSERVED": float(obs), "FULL_PREDICTED": float(full_pred),
                                              "ABLATED_PREDICTED": float(abl_pred)})
                    done += 1
                    print(f"[SGNN V3] Stage 2 interaction {done}/{total}", flush=True)
    gate_df, pred_df, abl_df = pd.DataFrame(gates), pd.DataFrame(preds), pd.DataFrame(ablations)
    gate_df.to_csv(output_dir / "v3_stage2_interaction_gate_runs.csv", index=False)
    pred_df.to_csv(output_dir / "v3_stage2_interaction_predictions.csv", index=False)
    abl_df.to_csv(output_dir / "v3_stage2_interaction_ablation_predictions.csv", index=False)
    return gate_df, pred_df, abl_df


def _summarize_interaction_candidates(
    prepared: PreparedData,
    gate_df: pd.DataFrame,
    abl_df: pd.DataFrame,
    target_signal: pd.DataFrame,
) -> pd.DataFrame:
    columns = ["TARGET", "INTERACTION", "V231_SELECTED_INTERACTION"]
    if gate_df.empty:
        return pd.DataFrame(columns=columns)
    summary = (
        gate_df.groupby(["TARGET", "INTERACTION", "IS_NULL_INTERACTION"], as_index=False)
        .agg(
            MEDIAN_RANK=("RANK", "median"),
            TOP5_FREQUENCY=("RANK", lambda x: float(np.mean(np.asarray(x) <= 5))),
            RUN_NULL_MAX_EXCEEDANCE_FREQUENCY=("EXCEEDS_RUN_NULL_MAX", "mean"),
            MEAN_INTERACTION_GATE_SCORE=("INTERACTION_GATE_SCORE", "mean"),
        )
    )
    ls = (
        gate_df.groupby(["TARGET", "INTERACTION", "LAMBDA_GATE"], as_index=False)
        .agg(LAMBDA_TOP5_FREQUENCY=("RANK", lambda x: float(np.mean(np.asarray(x) <= 5))) )
        .groupby(["TARGET", "INTERACTION"], as_index=False)
        .agg(LAMBDA_TOP5_MEAN=("LAMBDA_TOP5_FREQUENCY", "mean"))
    )
    summary = summary.merge(ls, on=["TARGET", "INTERACTION"], how="left")

    repeat_rows = []
    for (target, interaction, repeat), g in abl_df.groupby(["TARGET", "INTERACTION", "REPEAT"]):
        pooled = g.groupby("ID", as_index=False).agg(
            OBSERVED=("OBSERVED", "first"),
            FULL_PREDICTED=("FULL_PREDICTED", "mean"),
            ABLATED_PREDICTED=("ABLATED_PREDICTED", "mean"),
        )
        delta = float(mean_squared_error(pooled["OBSERVED"], pooled["ABLATED_PREDICTED"]) -
                      mean_squared_error(pooled["OBSERVED"], pooled["FULL_PREDICTED"]))
        repeat_rows.append({"TARGET": target, "INTERACTION": interaction, "REPEAT": repeat, "DELTA_MSE": delta})
    repeat_df = pd.DataFrame(repeat_rows)
    repeat_summary = (
        repeat_df.groupby(["TARGET", "INTERACTION"], as_index=False)
        .agg(
            MEAN_REPEAT_DELTA_MSE=("DELTA_MSE", "mean"),
            MEDIAN_REPEAT_DELTA_MSE=("DELTA_MSE", "median"),
            POSITIVE_REPEAT_FRACTION=("DELTA_MSE", lambda x: float(np.mean(np.asarray(x) > 0))),
        )
    )
    summary = summary.merge(repeat_summary, on=["TARGET", "INTERACTION"], how="left")
    signal_map = dict(zip(target_signal["TARGET"], target_signal["TARGET_HAS_PREDICTIVE_SIGNAL"].astype(bool)))
    summary["TARGET_HAS_PREDICTIVE_SIGNAL"] = summary["TARGET"].map(signal_map).fillna(False)
    real_names = {_interaction_name(p) for p in prepared.real_interaction_pairs}
    summary["IS_REAL_INTERACTION"] = summary["INTERACTION"].isin(real_names)
    summary["V231_INTERACTION_GATE_STABLE"] = (
        ~summary["IS_NULL_INTERACTION"].astype(bool)
        & summary["IS_REAL_INTERACTION"].astype(bool)
        & (summary["MEDIAN_RANK"] <= 5)
        & (summary["TOP5_FREQUENCY"] >= 0.50)
        & (summary["RUN_NULL_MAX_EXCEEDANCE_FREQUENCY"] >= 0.50)
        & (summary["LAMBDA_TOP5_MEAN"] >= 0.50)
    )
    summary["V231_ABLATION_SUPPORTED"] = (
        (summary["MEAN_REPEAT_DELTA_MSE"] > 0)
        & (summary["MEDIAN_REPEAT_DELTA_MSE"] > 0)
        & (summary["POSITIVE_REPEAT_FRACTION"] >= 0.80)
    )
    summary["V231_SELECTED_INTERACTION"] = (
        summary["TARGET_HAS_PREDICTIVE_SIGNAL"].astype(bool)
        & summary["V231_INTERACTION_GATE_STABLE"].astype(bool)
        & summary["V231_ABLATION_SUPPORTED"].astype(bool)
    )
    return summary


def _run_conditional_v231(
    prepared: PreparedData,
    run_cfg: V3RunConfig,
    target_signal: pd.DataFrame,
    main_stability: pd.DataFrame,
    interaction_candidates: pd.DataFrame,
    device: str,
    output_dir: Path,
) -> pd.DataFrame:
    signal_map = dict(zip(target_signal["TARGET"], target_signal["TARGET_HAS_PREDICTIVE_SIGNAL"].astype(bool)))
    rows = []
    conditional_gate_tables = []
    for target in prepared.targets:
        selected_interactions = []
        if not interaction_candidates.empty:
            selected_interactions = interaction_candidates.loc[
                interaction_candidates["TARGET"].eq(target)
                & interaction_candidates["V231_SELECTED_INTERACTION"].astype(bool),
                "INTERACTION",
            ].tolist()
        if not selected_interactions:
            stable_map = main_stability.loc[main_stability["TARGET"].eq(target)].set_index("FEATURE")["FEATURE_STABLE"].to_dict()
            for feature in prepared.real_features:
                rows.append({"TARGET": target, "FEATURE": feature,
                             "FINAL_SELECTED_V231": bool(signal_map.get(target, False) and stable_map.get(feature, False)),
                             "V231_SELECTION_SOURCE": "V22_MAIN_BASELINE"})
            continue

        cv = RepeatedKFold(n_splits=run_cfg.n_splits, n_repeats=run_cfg.n_repeats, random_state=run_cfg.base_seed)
        y = prepared.model_frame[target].astype(float)
        forced_parents = sorted({_interaction_parents(name)[0] for name in selected_interactions} |
                                {_interaction_parents(name)[1] for name in selected_interactions})
        for split_number, (train_idx, test_idx) in enumerate(cv.split(prepared.X), start=1):
            repeat = ((split_number - 1) // run_cfg.n_splits) + 1
            fold = ((split_number - 1) % run_cfg.n_splits) + 1
            X_train = prepared.X.iloc[train_idx].reset_index(drop=True)
            X_test = prepared.X.iloc[test_idx].reset_index(drop=True)
            y_train = y.iloc[train_idx].reset_index(drop=True)
            y_test = y.iloc[test_idx].reset_index(drop=True)
            for lam in run_cfg.lambda_grid:
                for init0 in range(run_cfg.network_seeds_per_fold):
                    seed = run_cfg.base_seed + split_number * 1000 + int(lam * 10000) + init0
                    fit = train_conditional_sgnn_v231(
                        X_train, y_train, X_test, y_test, prepared.continuous_features,
                        selected_interactions, seed, lam, run_cfg.conditional_config, device=device,
                    )
                    ranks = _rank_desc(fit["gate_scores"])
                    for feature, score, rank in zip(fit["gated_feature_names"], fit["gate_scores"], ranks):
                        conditional_gate_tables.append({"TARGET": target, "REPEAT": repeat, "FOLD": fold,
                                                        "LAMBDA_GATE": lam, "INIT_INDEX": init0 + 1, "SEED": seed,
                                                        "FEATURE": feature, "GATE_SCORE": float(score), "RANK": float(rank)})
        target_gates = pd.DataFrame(conditional_gate_tables)
        target_gates = target_gates.loc[target_gates["TARGET"].eq(target)]
        conditional_stability = _summarize_feature_stability(target_gates, prepared.null_features)
        stable_map = conditional_stability.set_index("FEATURE")["FEATURE_STABLE"].to_dict() if not conditional_stability.empty else {}
        for feature in prepared.real_features:
            if feature in forced_parents:
                selected = bool(signal_map.get(target, False))
                source = "INTERACTION_PARENT_STRONG_HIERARCHY"
            else:
                selected = bool(signal_map.get(target, False) and stable_map.get(feature, False))
                source = "CONDITIONAL_MAIN_REFIT"
            rows.append({"TARGET": target, "FEATURE": feature, "FINAL_SELECTED_V231": selected,
                         "V231_SELECTION_SOURCE": source})
    conditional_df = pd.DataFrame(conditional_gate_tables)
    if not conditional_df.empty:
        conditional_df.to_csv(output_dir / "v3_stage2_conditional_main_gate_runs.csv", index=False)
        _summarize_feature_stability(conditional_df, prepared.null_features).to_csv(
            output_dir / "v3_stage2_conditional_main_stability.csv", index=False
        )
    return pd.DataFrame(rows)


def _subsample_indices(n: int, fraction: float, seed: int, strata: pd.Series | None) -> tuple[np.ndarray, str]:
    indices = np.arange(n)
    if strata is not None:
        counts = strata.value_counts()
        if len(counts) > 1 and int(counts.min()) >= 2:
            selected, _ = train_test_split(indices, train_size=fraction, random_state=seed,
                                           shuffle=True, stratify=strata)
            return np.sort(np.asarray(selected, dtype=int)), "configured_stratified"
    rng = np.random.default_rng(seed)
    size = max(2, int(round(n * fraction)))
    return np.sort(rng.choice(indices, size=size, replace=False).astype(int)), "unstratified"


def _outer_splits(n: int, n_folds: int, seed: int, strata: pd.Series | None):
    indices = np.arange(n)
    if strata is not None:
        counts = strata.value_counts()
        if len(counts) > 1 and int(counts.min()) >= n_folds:
            skf = StratifiedKFold(n_splits=n_folds, shuffle=True, random_state=seed)
            return list(skf.split(indices, strata)), "configured_stratified"
    kf = KFold(n_splits=n_folds, shuffle=True, random_state=seed)
    return list(kf.split(indices)), "kfold"


def _wilson_interval(successes: int, total: int, z: float = 1.96) -> tuple[float, float]:
    if total <= 0:
        return float("nan"), float("nan")
    p = successes / total
    denom = 1.0 + z * z / total
    center = (p + z * z / (2.0 * total)) / denom
    half = z * math.sqrt((p * (1.0 - p) + z * z / (4.0 * total)) / total) / denom
    return max(0.0, center - half), min(1.0, center + half)




def _set_population_thread_environment() -> None:
    """Limit each population worker to one numerical-compute thread."""
    os.environ["OMP_NUM_THREADS"] = "1"
    os.environ["MKL_NUM_THREADS"] = "1"
    os.environ["OPENBLAS_NUM_THREADS"] = "1"
    os.environ["NUMEXPR_NUM_THREADS"] = "1"


def _population_worker_init() -> None:
    """Initialize one spawned CPU worker deterministically."""
    _set_population_thread_environment()

    torch.set_num_threads(1)

    try:
        torch.set_num_interop_threads(1)
    except RuntimeError:
        # PyTorch permits this only before inter-op work begins.
        # Spawned workers should normally reach this before any work.
        pass


def _run_one_population_interaction_resample(
    resample_id: int,
    prepared: PreparedData,
    run_cfg: V3RunConfig,
    device: str,
) -> tuple[int, np.ndarray, pd.DataFrame]:
    """Run one complete Stage 3 population resample."""

    cfg = _interaction_config(
        run_cfg,
        prepared.interaction_pairs,
    )

    null_names = {
        _interaction_name(p)
        for p in prepared.null_interaction_pairs
    }

    idx, sample_mode = _subsample_indices(
        len(prepared.X),
        run_cfg.subject_fraction,
        run_cfg.population_resample_seed_base + resample_id,
        prepared.strata,
    )

    X_sub = (
        prepared.X
        .iloc[idx]
        .reset_index(drop=True)
    )

    strata_sub = (
        prepared.strata
        .iloc[idx]
        .reset_index(drop=True)
        if prepared.strata is not None
        else None
    )

    splits, fold_mode = _outer_splits(
        len(idx),
        run_cfg.population_n_folds,
        run_cfg.population_resample_seed_base + 1000 + resample_id,
        strata_sub,
    )

    target_summaries = []

    for target in prepared.targets:

        y_sub = (
            prepared.model_frame
            .iloc[idx][target]
            .reset_index(drop=True)
        )

        interaction_rows = []

        full_oof = np.full(
            len(idx),
            np.nan,
        )

        ablated_oof: dict[str, np.ndarray] = {}
        fold_help: dict[str, list[bool]] = {}

        for fold_i, (tr, te) in enumerate(
            splits,
            start=1,
        ):

            seed = (
                run_cfg.population_network_seed_base
                + fold_i
            )

            fit = train_sgnn_v23(
                X_sub.iloc[tr].reset_index(drop=True),
                y_sub.iloc[tr].reset_index(drop=True),
                X_sub.iloc[te].reset_index(drop=True),
                y_sub.iloc[te].reset_index(drop=True),
                prepared.continuous_features,
                seed,
                run_cfg.fixed_lambda,
                cfg,
                device=device,
            )

            full_pred = np.asarray(
                fit["predictions"],
                dtype=float,
            )

            full_oof[te] = full_pred

            names = list(
                fit["interaction_names"]
            )

            scores = np.asarray(
                fit["interaction_gate_scores"],
                dtype=float,
            )

            ranks = _rank_desc_population(
                scores
            )

            null_scores = [
                score
                for name, score in zip(
                    names,
                    scores,
                )
                if name in null_names
            ]

            null_max = (
                float(max(null_scores))
                if null_scores
                else np.nan
            )

            full_mse = float(
                mean_squared_error(
                    y_sub.iloc[te],
                    full_pred,
                )
            )

            for name, score, rank in zip(
                names,
                scores,
                ranks,
            ):

                ap = np.asarray(
                    fit[
                        "interaction_ablation_predictions"
                    ][name],
                    dtype=float,
                )

                ablated_oof.setdefault(
                    name,
                    np.full(
                        len(idx),
                        np.nan,
                    ),
                )[te] = ap

                delta = float(
                    mean_squared_error(
                        y_sub.iloc[te],
                        ap,
                    )
                    - full_mse
                )

                fold_help.setdefault(
                    name,
                    [],
                ).append(
                    delta > 0
                )

                interaction_rows.append(
                    {
                        "TARGET": target,
                        "RESAMPLE": resample_id,
                        "FOLD": fold_i,
                        "INTERACTION": name,
                        "INTERACTION_GATE_SCORE": float(score),
                        "RANK": float(rank),
                        "TOP5": rank <= 5,
                        "IS_NULL_INTERACTION": name in null_names,
                        "EXCEEDS_RUN_NULL_MAX": bool(
                            np.isfinite(null_max)
                            and score > null_max
                        ),
                        "FOLD_DELTA_MSE": delta,
                    }
                )

        fold_df = pd.DataFrame(
            interaction_rows
        )

        summary = (
            fold_df
            .groupby(
                [
                    "TARGET",
                    "RESAMPLE",
                    "INTERACTION",
                    "IS_NULL_INTERACTION",
                ],
                as_index=False,
            )
            .agg(
                MEDIAN_RANK=(
                    "RANK",
                    "median",
                ),
                TOP5_FREQUENCY=(
                    "TOP5",
                    "mean",
                ),
                RUN_NULL_MAX_EXCEEDANCE_FREQUENCY=(
                    "EXCEEDS_RUN_NULL_MAX",
                    "mean",
                ),
                MEAN_INTERACTION_GATE_SCORE=(
                    "INTERACTION_GATE_SCORE",
                    "mean",
                ),
            )
        )

        pooled_rows = []

        for name, ap in ablated_oof.items():

            delta = float(
                mean_squared_error(
                    y_sub,
                    ap,
                )
                - mean_squared_error(
                    y_sub,
                    full_oof,
                )
            )

            pooled_rows.append(
                {
                    "TARGET": target,
                    "RESAMPLE": resample_id,
                    "INTERACTION": name,
                    "POOLED_DELTA_MSE": delta,
                    "POSITIVE_FOLD_DELTA_FRACTION": float(
                        np.mean(
                            fold_help[name]
                        )
                    ),
                }
            )

        summary = summary.merge(
            pd.DataFrame(
                pooled_rows
            ),
            on=[
                "TARGET",
                "RESAMPLE",
                "INTERACTION",
            ],
            how="left",
        )

        summary["SELECTED_IN_RESAMPLE"] = (
            ~summary[
                "IS_NULL_INTERACTION"
            ].astype(bool)
            & (
                summary["MEDIAN_RANK"]
                <= run_cfg.median_rank_max
            )
            & (
                summary["TOP5_FREQUENCY"]
                >= run_cfg.within_interaction_top5_min
            )
            & (
                summary[
                    "RUN_NULL_MAX_EXCEEDANCE_FREQUENCY"
                ]
                >= run_cfg.within_interaction_null_exceed_min
            )
            & (
                summary["POOLED_DELTA_MSE"]
                > 0
            )
            & (
                summary[
                    "POSITIVE_FOLD_DELTA_FRACTION"
                ]
                >= run_cfg.within_interaction_positive_fold_fraction_min
            )
        )

        summary["SAMPLE_MODE"] = (
            sample_mode
        )

        summary["FOLD_MODE"] = (
            fold_mode
        )

        target_summaries.append(
            summary
        )

    combined = (
        pd.concat(
            target_summaries,
            ignore_index=True,
        )
        if target_summaries
        else pd.DataFrame()
    )

    return (
        resample_id,
        idx,
        combined,
    )


def _run_one_population_main_resample(
    resample_id: int,
    idx: np.ndarray,
    prepared: PreparedData,
    run_cfg: V3RunConfig,
    v232_filter: pd.DataFrame,
    device: str,
) -> tuple[int, pd.DataFrame]:
    """Run one complete Stage 4 population resample."""

    X_sub = (
        prepared.X
        .iloc[idx]
        .reset_index(drop=True)
    )

    strata_sub = (
        prepared.strata
        .iloc[idx]
        .reset_index(drop=True)
        if prepared.strata is not None
        else None
    )

    splits, _ = _outer_splits(
        len(idx),
        run_cfg.population_n_folds,
        run_cfg.population_resample_seed_base + 1000 + resample_id,
        strata_sub,
    )

    target_summaries = []

    for target in prepared.targets:

        y_sub = (
            prepared.model_frame
            .iloc[idx][target]
            .reset_index(drop=True)
        )

        validated = []

        if not v232_filter.empty:

            validated = (
                v232_filter.loc[
                    v232_filter["TARGET"].eq(target)
                    & v232_filter[
                        "V232_VALIDATED_INTERACTION"
                    ].astype(bool),
                    "INTERACTION",
                ]
                .tolist()
            )

        gate_rows = []

        for fold_i, (tr, te) in enumerate(
            splits,
            start=1,
        ):

            seed = (
                run_cfg.population_network_seed_base
                + fold_i
            )

            if validated:

                fit = train_conditional_sgnn_v231(
                    X_sub.iloc[tr].reset_index(drop=True),
                    y_sub.iloc[tr].reset_index(drop=True),
                    X_sub.iloc[te].reset_index(drop=True),
                    y_sub.iloc[te].reset_index(drop=True),
                    prepared.continuous_features,
                    validated,
                    seed,
                    run_cfg.fixed_lambda,
                    run_cfg.conditional_config,
                    device=device,
                )

                features = list(
                    fit["gated_feature_names"]
                )

                scores = np.asarray(
                    fit["gate_scores"],
                    dtype=float,
                )

                mode = (
                    "interaction_conditioned"
                )

            else:

                fit = train_sgnn_v22(
                    X_sub.iloc[tr].reset_index(drop=True),
                    y_sub.iloc[tr].reset_index(drop=True),
                    X_sub.iloc[te].reset_index(drop=True),
                    y_sub.iloc[te].reset_index(drop=True),
                    prepared.continuous_features,
                    seed,
                    run_cfg.fixed_lambda,
                    run_cfg.main_config,
                    device=device,
                )

                features = list(
                    X_sub.columns
                )

                scores = np.asarray(
                    fit["gate_scores"],
                    dtype=float,
                )

                mode = "main_only"

            ranks = _rank_desc_population(
                scores
            )

            null_scores = [
                score
                for feature, score in zip(
                    features,
                    scores,
                )
                if feature in prepared.null_features
            ]

            if not null_scores:
                raise RuntimeError(
                    "No artificial null feature remains "
                    "in V3 population main audit"
                )

            null_max = float(
                max(null_scores)
            )

            for feature, score, rank in zip(
                features,
                scores,
                ranks,
            ):

                gate_rows.append(
                    {
                        "TARGET": target,
                        "RESAMPLE": resample_id,
                        "FOLD": fold_i,
                        "FEATURE": feature,
                        "GATE_SCORE": float(score),
                        "RANK": float(rank),
                        "TOP5": rank <= 5,
                        "IS_NULL_FEATURE": (
                            feature
                            in prepared.null_features
                        ),
                        "EXCEEDS_RUN_NULL_MAX": (
                            score > null_max
                        ),
                        "AUDIT_MODE": mode,
                    }
                )

        fold_df = pd.DataFrame(
            gate_rows
        )

        summary = (
            fold_df
            .groupby(
                [
                    "TARGET",
                    "RESAMPLE",
                    "FEATURE",
                    "IS_NULL_FEATURE",
                    "AUDIT_MODE",
                ],
                as_index=False,
            )
            .agg(
                MEDIAN_RANK=(
                    "RANK",
                    "median",
                ),
                TOP5_FREQUENCY=(
                    "TOP5",
                    "mean",
                ),
                RUN_NULL_MAX_EXCEEDANCE_FREQUENCY=(
                    "EXCEEDS_RUN_NULL_MAX",
                    "mean",
                ),
                MEAN_GATE_SCORE=(
                    "GATE_SCORE",
                    "mean",
                ),
            )
        )

        summary[
            "SELECTED_IN_RESAMPLE"
        ] = (
            ~summary[
                "IS_NULL_FEATURE"
            ].astype(bool)
            & (
                summary["MEDIAN_RANK"]
                <= run_cfg.median_rank_max
            )
            & (
                summary["TOP5_FREQUENCY"]
                >= run_cfg.within_main_top5_min
            )
            & (
                summary[
                    "RUN_NULL_MAX_EXCEEDANCE_FREQUENCY"
                ]
                >= run_cfg.within_main_null_exceed_min
            )
        )

        target_summaries.append(
            summary
        )

    combined = pd.concat(
        target_summaries,
        ignore_index=True,
    )

    return (
        resample_id,
        combined,
    )


def _run_population_interaction_audit(
    prepared: PreparedData,
    run_cfg: V3RunConfig,
    interaction_candidates: pd.DataFrame,
    device: str,
    output_dir: Path,
):
    candidate_keys: set[tuple[str, str]] = set()

    if not interaction_candidates.empty:

        selected_rows = interaction_candidates.loc[
            interaction_candidates[
                "V231_SELECTED_INTERACTION"
            ].astype(bool),
            [
                "TARGET",
                "INTERACTION",
            ],
        ]

        candidate_keys = set(
            map(
                tuple,
                selected_rows.itertuples(
                    index=False,
                    name=None,
                ),
            )
        )

    if (
        not candidate_keys
        or not prepared.interaction_pairs
    ):

        empty = pd.DataFrame(
            columns=[
                "TARGET",
                "INTERACTION",
                "V232_VALIDATED_INTERACTION",
            ]
        )

        empty.to_csv(
            output_dir
            / "v3_stage3_interaction_population_stability.csv",
            index=False,
        )

        return empty, {}

    resample_ids = list(
        range(
            1,
            run_cfg.n_resamples + 1,
        )
    )

    workers = min(
        run_cfg.population_workers,
        run_cfg.n_resamples,
    )

    if workers <= 1:

        results = [
            _run_one_population_interaction_resample(
                resample_id,
                prepared,
                run_cfg,
                device,
            )
            for resample_id in resample_ids
        ]

    else:

        _set_population_thread_environment()

        ctx = mp.get_context(
            "spawn"
        )

        with ProcessPoolExecutor(
            max_workers=workers,
            mp_context=ctx,
            initializer=_population_worker_init,
        ) as executor:

            results = list(
                executor.map(
                    _run_one_population_interaction_resample,
                    resample_ids,
                    repeat(prepared),
                    repeat(run_cfg),
                    repeat(device),
                )
            )

    all_summaries = []
    resample_indices: dict[int, np.ndarray] = {}

    for (
        resample_id,
        idx,
        summary,
    ) in results:

        resample_indices[
            resample_id
        ] = idx

        all_summaries.append(
            summary
        )

        print(
            f"[SGNN V3] Stage 3 interaction population "
            f"resample {resample_id}/{run_cfg.n_resamples}",
            flush=True,
        )

    summaries = (
        pd.concat(
            all_summaries,
            ignore_index=True,
        )
        if all_summaries
        else pd.DataFrame()
    )

    summaries.to_csv(
        output_dir
        / "v3_stage3_interaction_resample_summaries.csv",
        index=False,
    )

    rows = []

    for (
        target,
        name,
    ), g in summaries.groupby(
        [
            "TARGET",
            "INTERACTION",
        ]
    ):

        selected = int(
            g[
                "SELECTED_IN_RESAMPLE"
            ]
            .astype(bool)
            .sum()
        )

        total = int(
            g["RESAMPLE"]
            .nunique()
        )

        freq = (
            selected / total
            if total
            else np.nan
        )

        wilson_lo, wilson_hi = (
            _wilson_interval(
                selected,
                total,
            )
        )

        is_candidate = (
            target,
            name,
        ) in candidate_keys

        rows.append(
            {
                "TARGET": target,
                "INTERACTION": name,
                "N_RESAMPLES_OBSERVED": total,
                "N_SELECTED_RESAMPLES": selected,
                "RESAMPLE_SELECTION_FREQUENCY": freq,
                "WILSON_95_LOWER": wilson_lo,
                "WILSON_95_UPPER": wilson_hi,
                "V231_SELECTED_INTERACTION": is_candidate,
                "RESAMPLE_STABLE_V232": bool(
                    total == run_cfg.n_resamples
                    and freq
                    >= run_cfg.interaction_resample_stability_min
                ),
                "V232_VALIDATED_INTERACTION": bool(
                    is_candidate
                    and total == run_cfg.n_resamples
                    and freq
                    >= run_cfg.interaction_resample_stability_min
                ),
            }
        )

    final = pd.DataFrame(
        rows
    )

    final.to_csv(
        output_dir
        / "v3_stage3_interaction_population_stability.csv",
        index=False,
    )

    return (
        final,
        resample_indices,
    )




def _run_population_main_audit(
    prepared: PreparedData,
    run_cfg: V3RunConfig,
    v232_filter: pd.DataFrame,
    resample_indices: dict[int, np.ndarray],
    device: str,
    output_dir: Path,
):
    if not resample_indices:

        for resample_id in range(
            1,
            run_cfg.n_resamples + 1,
        ):

            idx, _ = _subsample_indices(
                len(prepared.X),
                run_cfg.subject_fraction,
                run_cfg.population_resample_seed_base
                + resample_id,
                prepared.strata,
            )

            resample_indices[
                resample_id
            ] = idx

    resample_ids = list(
        range(
            1,
            run_cfg.n_resamples + 1,
        )
    )

    workers = min(
        run_cfg.population_workers,
        run_cfg.n_resamples,
    )

    if workers <= 1:

        results = [
            _run_one_population_main_resample(
                resample_id,
                resample_indices[
                    resample_id
                ],
                prepared,
                run_cfg,
                v232_filter,
                device,
            )
            for resample_id in resample_ids
        ]

    else:

        _set_population_thread_environment()

        ctx = mp.get_context(
            "spawn"
        )

        with ProcessPoolExecutor(
            max_workers=workers,
            mp_context=ctx,
            initializer=_population_worker_init,
        ) as executor:

            results = list(
                executor.map(
                    _run_one_population_main_resample,
                    resample_ids,
                    (
                        resample_indices[
                            resample_id
                        ]
                        for resample_id
                        in resample_ids
                    ),
                    repeat(prepared),
                    repeat(run_cfg),
                    repeat(v232_filter),
                    repeat(device),
                )
            )

    all_summaries = []

    for (
        resample_id,
        summary,
    ) in results:

        all_summaries.append(
            summary
        )

        print(
            f"[SGNN V3] Stage 4 main population "
            f"resample {resample_id}/{run_cfg.n_resamples}",
            flush=True,
        )

    summaries = pd.concat(
        all_summaries,
        ignore_index=True,
    )

    summaries.to_csv(
        output_dir
        / "v3_stage4_main_resample_summaries.csv",
        index=False,
    )

    rows = []

    for (
        target,
        feature,
    ), g in summaries.groupby(
        [
            "TARGET",
            "FEATURE",
        ]
    ):

        selected = int(
            g[
                "SELECTED_IN_RESAMPLE"
            ]
            .astype(bool)
            .sum()
        )

        total = int(
            g["RESAMPLE"]
            .nunique()
        )

        freq = (
            selected / total
            if total
            else np.nan
        )

        rows.append(
            {
                "TARGET": target,
                "FEATURE": feature,
                "N_RESAMPLES_OBSERVED": total,
                "N_SELECTED_RESAMPLES": selected,
                "RESAMPLE_SELECTION_FREQUENCY": freq,
                "RESAMPLE_STABLE_V3": bool(
                    total == run_cfg.n_resamples
                    and freq
                    >= run_cfg.main_resample_stability_min
                ),
                "MEAN_MEDIAN_RANK": float(
                    g["MEDIAN_RANK"].mean()
                ),
                "MEAN_TOP5_FREQUENCY": float(
                    g[
                        "TOP5_FREQUENCY"
                    ].mean()
                ),
                "MEAN_NULL_EXCEEDANCE_FREQUENCY": float(
                    g[
                        "RUN_NULL_MAX_EXCEEDANCE_FREQUENCY"
                    ].mean()
                ),
            }
        )

    stability = pd.DataFrame(
        rows
    )

    stability.to_csv(
        output_dir
        / "v3_stage4_main_population_stability.csv",
        index=False,
    )

    return stability



def _final_evidence(
    prepared: PreparedData,
    target_signal: pd.DataFrame,
    v231_final: pd.DataFrame,
    interaction_candidates: pd.DataFrame,
    v232_filter: pd.DataFrame,
    main_stability: pd.DataFrame,
) -> pd.DataFrame:
    signal_map = dict(zip(target_signal["TARGET"], target_signal["TARGET_HAS_PREDICTIVE_SIGNAL"].astype(bool)))
    v231_map = {(r.TARGET, r.FEATURE): bool(r.FINAL_SELECTED_V231) for r in v231_final.itertuples(index=False)}
    main_map = {(r.TARGET, r.FEATURE): r for r in main_stability.itertuples(index=False)} if not main_stability.empty else {}
    validated_map: dict[str, set[str]] = {t: set() for t in prepared.targets}
    if not v232_filter.empty:
        for r in v232_filter.itertuples(index=False):
            if bool(r.V232_VALIDATED_INTERACTION):
                validated_map.setdefault(r.TARGET, set()).add(r.INTERACTION)
    parent_map = {t: set() for t in prepared.targets}
    for target, names in validated_map.items():
        for name in names:
            parent_map[target].update(_interaction_parents(name))

    fmap = prepared.feature_map.set_index("ENCODED_FEATURE").to_dict("index") if not prepared.feature_map.empty else {}
    rows = []
    for target in prepared.targets:
        signal = bool(signal_map.get(target, False))
        for feature in prepared.real_features:
            is_parent = feature in parent_map.get(target, set())
            candidate = bool(v231_map.get((target, feature), False))
            m = main_map.get((target, feature))
            stable = bool(getattr(m, "RESAMPLE_STABLE_V3", False)) if m is not None else False
            freq = float(getattr(m, "RESAMPLE_SELECTION_FREQUENCY", np.nan)) if m is not None else np.nan
            if not signal:
                cls, detail = "NOT_SUPPORTED", "REJECTED_NO_TARGET_SIGNAL"
            elif is_parent:
                cls, detail = "ROBUST", "ROBUST_INTERACTION_PARENT"
            elif candidate and stable:
                cls, detail = "ROBUST", "ROBUST_MAIN"
            elif candidate:
                cls, detail = "UNCERTAIN", "UNCERTAIN_CANDIDATE"
            else:
                cls, detail = "NOT_SUPPORTED", "NOT_CANDIDATE"
            meta = fmap.get(feature, {})
            rows.append({
                "TARGET": target,
                "FEATURE": feature,
                "SOURCE_FEATURE": meta.get("SOURCE_FEATURE", feature),
                "FEATURE_TYPE": "MAIN",
                "PARENT_1": "",
                "PARENT_2": "",
                "V3_CLASS": cls,
                "FINAL_SELECTED_V3": cls == "ROBUST",
                "V3_STATUS_DETAIL": detail,
                "TARGET_HAS_PREDICTIVE_SIGNAL": signal,
                "V231_CANDIDATE": candidate,
                "POPULATION_SELECTION_FREQUENCY": freq,
                "POPULATION_STABLE": stable,
                "IS_VALIDATED_INTERACTION_PARENT": is_parent,
            })

    interaction_candidate_map = {}
    if not interaction_candidates.empty:
        interaction_candidate_map = {(r.TARGET, r.INTERACTION): bool(r.V231_SELECTED_INTERACTION)
                                     for r in interaction_candidates.itertuples(index=False)}
    filter_map = {}
    if not v232_filter.empty:
        filter_map = {(r.TARGET, r.INTERACTION): r for r in v232_filter.itertuples(index=False)}
    for target in prepared.targets:
        signal = bool(signal_map.get(target, False))
        for pair in prepared.real_interaction_pairs:
            name = _interaction_name(pair)
            candidate = interaction_candidate_map.get((target, name), False)
            rr = filter_map.get((target, name))
            validated = bool(getattr(rr, "V232_VALIDATED_INTERACTION", False)) if rr is not None else False
            freq = float(getattr(rr, "RESAMPLE_SELECTION_FREQUENCY", np.nan)) if rr is not None else np.nan
            if not signal:
                cls, detail = "NOT_SUPPORTED", "REJECTED_NO_TARGET_SIGNAL"
            elif validated:
                cls, detail = "ROBUST", "ROBUST_INTERACTION"
            elif candidate:
                cls, detail = "UNCERTAIN", "UNCERTAIN_INTERACTION_CANDIDATE"
            else:
                cls, detail = "NOT_SUPPORTED", "NOT_INTERACTION_CANDIDATE"
            rows.append({
                "TARGET": target,
                "FEATURE": name,
                "SOURCE_FEATURE": "",
                "FEATURE_TYPE": "INTERACTION",
                "PARENT_1": pair[0],
                "PARENT_2": pair[1],
                "V3_CLASS": cls,
                "FINAL_SELECTED_V3": cls == "ROBUST",
                "V3_STATUS_DETAIL": detail,
                "TARGET_HAS_PREDICTIVE_SIGNAL": signal,
                "V231_CANDIDATE": candidate,
                "POPULATION_SELECTION_FREQUENCY": freq,
                "POPULATION_STABLE": validated,
                "IS_VALIDATED_INTERACTION_PARENT": False,
            })
    final = pd.DataFrame(rows)
    if final.empty:
        return final
    source_map = dict(zip(prepared.feature_map["ENCODED_FEATURE"], prepared.feature_map["SOURCE_FEATURE"]))
    final["PARENT_1_SOURCE"] = final["PARENT_1"].map(source_map).fillna("")
    final["PARENT_2_SOURCE"] = final["PARENT_2"].map(source_map).fillna("")
    final["METHOD"] = "SGNN_V3"
    final["EVIDENCE_CLASS"] = final["V3_CLASS"]
    final["SUPPORT"] = final["V3_CLASS"].eq("ROBUST")
    final["STABILITY"] = final["POPULATION_SELECTION_FREQUENCY"]
    final["RANK"] = np.nan
    final["SCORE"] = np.nan
    return final


def run_v3(cfg: dict[str, Any], config_path: Path, output_dir: Path, run_mode: str,
           input_override: str = "", device_override: str = "") -> Path:
    sgnn_cfg = cfg.get("sgnn", {}) or {}
    base_seed = int(sgnn_cfg.get("base_seed", 20260704))
    min_cell_count = int(sgnn_cfg.get("min_interaction_cell_count", 2))
    run_cfg = _config_for_mode(run_mode, base_seed, min_cell_count)
    device = device_override or str(sgnn_cfg.get("device", "auto"))
    if device == "auto":
        device = "cuda" if torch.cuda.is_available() else "cpu"

    population_workers = int(
        sgnn_cfg.get("population_workers", run_cfg.population_workers)
    )

    if population_workers < 1:
        raise ValueError("sgnn.population_workers must be >= 1")

    if population_workers > 1 and device != "cpu":
        raise ValueError(
            "Population multiprocessing is currently validated only for CPU execution."
        )

    run_cfg = replace(
        run_cfg,
        population_workers=population_workers,
    )
    random.seed(base_seed)
    np.random.seed(base_seed)
    torch.manual_seed(base_seed)

    prepared = prepare_data(cfg, config_path, output_dir, input_override=input_override)
    print(
        f"[SGNN V3] prepared {len(prepared.X)} subjects, {len(prepared.targets)} targets, "
        f"{len(prepared.real_features)} real encoded features, "
        f"{len(prepared.real_interaction_pairs)} real-real interaction pairs, "
        f"{len(prepared.null_interaction_pairs)} null-calibration pairs.", flush=True
    )

    main_stability, main_predictions = _run_stage1_main(prepared, run_cfg, device, output_dir)
    interaction_gates, interaction_predictions, ablation_predictions = _run_stage2_interactions(
        prepared, run_cfg, device, output_dir
    )
    # Preserve the frozen target-level guard: target signal is established by
    # the V2.2 main-effect OOF grid and is not rescued by a later interaction fit.
    target_signal = _target_signal(main_predictions, prepared.targets, run_cfg.lambda_grid)
    target_signal.to_csv(output_dir / "v3_target_signal.csv", index=False)

    interaction_candidates = _summarize_interaction_candidates(
        prepared, interaction_gates, ablation_predictions, target_signal
    )
    interaction_candidates.to_csv(output_dir / "v3_stage2_interaction_candidates.csv", index=False)

    v231_final = _run_conditional_v231(
        prepared, run_cfg, target_signal, main_stability, interaction_candidates, device, output_dir
    )
    v231_final.to_csv(output_dir / "v3_stage2_main_candidates.csv", index=False)

    v232_filter, resample_indices = _run_population_interaction_audit(
        prepared, run_cfg, interaction_candidates, device, output_dir
    )
    population_main = _run_population_main_audit(
        prepared, run_cfg, v232_filter, resample_indices, device, output_dir
    )
    final = _final_evidence(
        prepared, target_signal, v231_final, interaction_candidates, v232_filter, population_main
    )
    final_path = output_dir / "sgnn_v3_final_evidence.csv"
    final.to_csv(final_path, index=False)
    consensus_columns = [
        "TARGET", "FEATURE", "FEATURE_TYPE", "METHOD", "RANK", "SCORE",
        "STABILITY", "SUPPORT", "EVIDENCE_CLASS", "PARENT_1", "PARENT_2",
        "SOURCE_FEATURE", "PARENT_1_SOURCE", "PARENT_2_SOURCE",
    ]
    final[consensus_columns].to_csv(output_dir / "sgnn_v3_consensus_evidence.csv", index=False)

    run_manifest = {
        "method": "SGNN V3 integrated production runner",
        "version": VERSION,
        "run_mode": run_mode,
        "device": device,
        "config": {
            **asdict(run_cfg),
            "main_config": run_cfg.main_config.to_dict(),
            "conditional_config": run_cfg.conditional_config.to_dict(),
        },
        "scientific_lineage": ["V2.2 main baseline", "V2.3.1 interaction ablation/conditional refit",
                               "V2.3.2 population interaction stability", "V2.4 conditional population evidence"],
        "v3_generalizations_requiring_revalidation": [
            "generic K-1 categorical encoding",
            "explicit eligible binary interaction-pair whitelist",
            "generic optional population stratification instead of historical fixed scenario strata",
            "single integrated orchestration rather than scenario notebooks",
        ],
        "final_evidence_file": str(final_path),
    }
    # Convert dataclass-containing values safely.
    run_manifest["config"]["main_config"] = run_cfg.main_config.to_dict()
    run_manifest["config"]["conditional_config"] = run_cfg.conditional_config.to_dict()
    run_manifest["config"]["lambda_grid"] = list(run_cfg.lambda_grid)
    (output_dir / "sgnn_v3_run_manifest.json").write_text(json.dumps(run_manifest, indent=2, default=str), encoding="utf-8")
    print(f"[SGNN V3] completed. Final evidence: {final_path}", flush=True)
    return final_path


def main() -> None:
    parser = argparse.ArgumentParser(description="SGNN V3 integrated PopPK covariate-screening runner")
    parser.add_argument("--config", required=True, help="Project YAML")
    parser.add_argument("--input", default="", help="Optional subject-level CSV override")
    parser.add_argument("--output", required=True, help="Output directory")
    parser.add_argument("--run-mode", choices=("smoke", "full"), default="full")
    parser.add_argument("--device", default="", help="Override device: cpu/cuda")
    parser.add_argument("--prepare-only", action="store_true")
    args = parser.parse_args()

    config_path = Path(args.config).expanduser().resolve()
    cfg = _read_yaml(config_path)
    output_dir = Path(args.output).expanduser().resolve()
    output_dir.mkdir(parents=True, exist_ok=True)
    if args.prepare_only:
        prepared = prepare_data(cfg, config_path, output_dir, input_override=args.input)
        print(
            f"[SGNN V3] prepare-only: {len(prepared.X)} subjects, {len(prepared.real_features)} real features, "
            f"{len(prepared.real_interaction_pairs)} real interaction pairs, "
            f"{len(prepared.null_interaction_pairs)} null-calibration pairs.", flush=True
        )
        return
    run_v3(cfg, config_path, output_dir, args.run_mode, args.input, args.device)


if __name__ == "__main__":
    main()
