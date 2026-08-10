"""SGNN V2.3.2 subject-composition resampling audit.

V2.3.2 is a stability filter layered on top of completed V2.3.1 results.
It does not broaden discovery.  The V2.3.1 selected features/interactions are
candidate sets; V2.3.2 asks whether those candidates recur when the cohort
composition changes.

Full-mode audit:
- 20 deterministic 80% subject subsamples without replacement;
- stratification by SMOKING_HISTORY x LIVER_METS when feasible;
- one fixed middle pruning lambda (0.05), intentionally not tuned per resample;
- one deterministic network seed per outer fold;
- 5-fold OOF main-only V2.2 and interaction V2.3 fits per resample;
- within-resample main support: median rank <= 5, top-5 >= 3/5 folds,
  above same-run null max >= 3/5 folds;
- within-resample interaction support: analogous gate criteria plus positive
  held-out ablation Delta-MSE and benefit in >= 4/5 folds;
- across-resample stability: selected in >= 70% of subject subsamples.

The 70% cutoff and all audit settings are prespecified development choices and
must not be changed after observing XOR/N50 V2.3.2 outcomes.
"""

from __future__ import annotations

from dataclasses import asdict, dataclass
from math import sqrt
from typing import Iterable, Sequence

import numpy as np
import pandas as pd
import torch
from sklearn.metrics import mean_squared_error, r2_score
from sklearn.model_selection import KFold, StratifiedKFold, train_test_split

from sgnn_v22_frozen_core import SGNNV22Config, train_sgnn_v22
from sgnn_v231_core import SGNNV23Config, interaction_parents, train_sgnn_v23


@dataclass(frozen=True)
class SGNNV232AuditConfig:
    n_resamples: int = 20
    subject_fraction: float = 0.80
    n_folds: int = 5
    fixed_lambda: float = 0.05
    resample_stability_min: float = 0.70
    within_main_top5_min: float = 0.60
    within_main_null_exceed_min: float = 0.60
    within_interaction_top5_min: float = 0.60
    within_interaction_null_exceed_min: float = 0.60
    within_interaction_positive_fold_fraction_min: float = 0.80
    median_rank_max: float = 5.0
    resample_seed_base: int = 20263200
    network_seed_base: int = 20263300

    def validate(self) -> None:
        if self.n_resamples < 1:
            raise ValueError("n_resamples must be positive")
        if not 0 < self.subject_fraction < 1:
            raise ValueError("subject_fraction must be between 0 and 1")
        if self.n_folds < 2:
            raise ValueError("n_folds must be at least 2")
        if self.fixed_lambda < 0:
            raise ValueError("fixed_lambda must be nonnegative")
        for value in [
            self.resample_stability_min,
            self.within_main_top5_min,
            self.within_main_null_exceed_min,
            self.within_interaction_top5_min,
            self.within_interaction_null_exceed_min,
            self.within_interaction_positive_fold_fraction_min,
        ]:
            if not 0 <= value <= 1:
                raise ValueError("frequency thresholds must be in [0, 1]")

    def to_dict(self) -> dict:
        return asdict(self)


def joint_binary_strata(df: pd.DataFrame) -> pd.Series:
    """Stable joint smoking/liver label used only to preserve broad cell balance."""
    return (
        df["SMOKING_HISTORY"].astype(int).astype(str)
        + "_"
        + df["LIVER_METS"].astype(int).astype(str)
    )


def subject_subsample_indices(
    df: pd.DataFrame,
    fraction: float,
    seed: int,
) -> tuple[np.ndarray, str]:
    """Sample subjects without replacement, stratifying by smoking/liver when feasible."""
    indices = np.arange(len(df))
    strata = joint_binary_strata(df)
    counts = strata.value_counts()
    can_stratify = len(counts) > 1 and int(counts.min()) >= 2
    if can_stratify:
        selected, _ = train_test_split(
            indices,
            train_size=fraction,
            random_state=seed,
            shuffle=True,
            stratify=strata,
        )
        mode = "joint_smoking_liver_stratified"
    else:
        rng = np.random.default_rng(seed)
        n = max(2, int(round(len(df) * fraction)))
        selected = rng.choice(indices, size=n, replace=False)
        mode = "unstratified_fallback"
    return np.sort(np.asarray(selected, dtype=int)), mode


def outer_splits(df_sub: pd.DataFrame, n_folds: int, seed: int):
    """Use joint-cell stratified folds when every cell can support n_folds."""
    strata = joint_binary_strata(df_sub).reset_index(drop=True)
    counts = strata.value_counts()
    if len(counts) > 1 and int(counts.min()) >= n_folds:
        splitter = StratifiedKFold(n_splits=n_folds, shuffle=True, random_state=seed)
        return list(splitter.split(np.arange(len(df_sub)), strata)), "joint_stratified"
    splitter = KFold(n_splits=n_folds, shuffle=True, random_state=seed)
    return list(splitter.split(np.arange(len(df_sub)))), "kfold_fallback"


def _rank_desc(values: np.ndarray) -> np.ndarray:
    return pd.Series(values).rank(method="min", ascending=False).to_numpy(dtype=float)


def _null_interaction(name: str, null_binary_name: str = "NULL_BINARY_1") -> bool:
    left, right = interaction_parents(name)
    return left == null_binary_name or right == null_binary_name


def run_resample_target_audit(
    *,
    df_sub: pd.DataFrame,
    X_sub: pd.DataFrame,
    target: str,
    continuous_columns: Iterable[str],
    null_features: Sequence[str],
    resample_id: int,
    audit_config: SGNNV232AuditConfig,
    main_config: SGNNV22Config,
    interaction_config: SGNNV23Config,
    device: torch.device | str,
) -> dict[str, pd.DataFrame | float | str]:
    """Run one resample's fixed-configuration main and interaction OOF audit."""
    audit_config.validate()
    y_sub = df_sub[target].reset_index(drop=True)
    X_sub = X_sub.reset_index(drop=True)
    df_sub = df_sub.reset_index(drop=True)

    splits, fold_mode = outer_splits(
        df_sub,
        audit_config.n_folds,
        seed=audit_config.resample_seed_base + 1000 + resample_id,
    )

    main_rows: list[dict] = []
    interaction_rows: list[dict] = []
    performance_rows: list[dict] = []
    full_oof = np.full(len(df_sub), np.nan, dtype=float)
    ablated_oof: dict[str, np.ndarray] = {}
    fold_delta: dict[str, list[float]] = {}

    feature_names = list(X_sub.columns)

    for fold_index, (train_idx, test_idx) in enumerate(splits, start=1):
        network_seed = audit_config.network_seed_base + fold_index
        X_train = X_sub.iloc[train_idx].reset_index(drop=True)
        X_test = X_sub.iloc[test_idx].reset_index(drop=True)
        y_train = y_sub.iloc[train_idx].reset_index(drop=True)
        y_test = y_sub.iloc[test_idx].reset_index(drop=True)

        main_result = train_sgnn_v22(
            X_train,
            y_train,
            X_test,
            y_test,
            continuous_columns=continuous_columns,
            seed=network_seed,
            lambda_gate=audit_config.fixed_lambda,
            config=main_config,
            device=device,
        )
        main_scores = np.asarray(main_result["gate_scores"], dtype=float)
        main_ranks = _rank_desc(main_scores)
        main_null_mask = np.array([name in set(null_features) for name in feature_names])
        main_null_max = float(np.max(main_scores[main_null_mask]))
        for name, score, rank in zip(feature_names, main_scores, main_ranks):
            main_rows.append({
                "TARGET": target,
                "RESAMPLE": resample_id,
                "FOLD": fold_index,
                "FEATURE": name,
                "GATE_SCORE": float(score),
                "RANK": float(rank),
                "TOP5": bool(rank <= 5),
                "IS_NULL_FEATURE": bool(name in set(null_features)),
                "RUN_NULL_MAX": main_null_max,
                "EXCEEDS_RUN_NULL_MAX": bool(score > main_null_max),
            })

        interaction_result = train_sgnn_v23(
            X_train,
            y_train,
            X_test,
            y_test,
            continuous_columns=continuous_columns,
            seed=network_seed,
            lambda_gate=audit_config.fixed_lambda,
            config=interaction_config,
            device=device,
        )
        full_pred = np.asarray(interaction_result["predictions"], dtype=float)
        full_oof[test_idx] = full_pred
        names = list(interaction_result["interaction_names"])
        scores = np.asarray(interaction_result["interaction_gate_scores"], dtype=float)
        ranks = _rank_desc(scores)
        null_mask = np.array([_null_interaction(name) for name in names], dtype=bool)
        null_max = float(np.max(scores[null_mask])) if null_mask.any() else float("nan")

        fold_full_mse = float(mean_squared_error(y_test, full_pred))
        performance_rows.append({
            "TARGET": target,
            "RESAMPLE": resample_id,
            "FOLD": fold_index,
            "INTERACTION_MODEL_OOF_MSE": fold_full_mse,
            "PREDICTOR_SELECTED_EPOCH": int(interaction_result["predictor_selected_epoch"]),
        })

        for name, score, rank in zip(names, scores, ranks):
            is_null = _null_interaction(name)
            ablated_pred = np.asarray(
                interaction_result["interaction_ablation_predictions"][name], dtype=float
            )
            if name not in ablated_oof:
                ablated_oof[name] = np.full(len(df_sub), np.nan, dtype=float)
                fold_delta[name] = []
            ablated_oof[name][test_idx] = ablated_pred
            delta_mse = float(mean_squared_error(y_test, ablated_pred) - fold_full_mse)
            fold_delta[name].append(delta_mse)
            interaction_rows.append({
                "TARGET": target,
                "RESAMPLE": resample_id,
                "FOLD": fold_index,
                "INTERACTION": name,
                "INTERACTION_GATE_SCORE": float(score),
                "RANK": float(rank),
                "TOP5": bool(rank <= 5),
                "IS_NULL_INTERACTION": bool(is_null),
                "RUN_NULL_INTERACTION_MAX": null_max,
                "EXCEEDS_RUN_NULL_MAX": bool(score > null_max) if np.isfinite(null_max) else False,
                "FOLD_DELTA_MSE": delta_mse,
                "FOLD_ABLATION_HELPED": bool(delta_mse > 0),
            })

    if np.isnan(full_oof).any():
        raise RuntimeError("Incomplete OOF predictions in resample audit")

    main_by_fold = pd.DataFrame(main_rows)
    interaction_by_fold = pd.DataFrame(interaction_rows)
    performance_by_fold = pd.DataFrame(performance_rows)

    main_summary = (
        main_by_fold.groupby(["TARGET", "RESAMPLE", "FEATURE", "IS_NULL_FEATURE"], as_index=False)
        .agg(
            MEDIAN_RANK=("RANK", "median"),
            TOP5_FREQUENCY=("TOP5", "mean"),
            RUN_NULL_MAX_EXCEEDANCE_FREQUENCY=("EXCEEDS_RUN_NULL_MAX", "mean"),
            MEAN_GATE_SCORE=("GATE_SCORE", "mean"),
        )
    )
    main_summary["SELECTED_IN_RESAMPLE"] = (
        ~main_summary["IS_NULL_FEATURE"].astype(bool)
        & (main_summary["MEDIAN_RANK"] <= audit_config.median_rank_max)
        & (main_summary["TOP5_FREQUENCY"] >= audit_config.within_main_top5_min)
        & (
            main_summary["RUN_NULL_MAX_EXCEEDANCE_FREQUENCY"]
            >= audit_config.within_main_null_exceed_min
        )
    )

    interaction_summary = (
        interaction_by_fold.groupby(
            ["TARGET", "RESAMPLE", "INTERACTION", "IS_NULL_INTERACTION"], as_index=False
        )
        .agg(
            MEDIAN_RANK=("RANK", "median"),
            TOP5_FREQUENCY=("TOP5", "mean"),
            RUN_NULL_MAX_EXCEEDANCE_FREQUENCY=("EXCEEDS_RUN_NULL_MAX", "mean"),
            MEAN_INTERACTION_GATE_SCORE=("INTERACTION_GATE_SCORE", "mean"),
            POSITIVE_FOLD_DELTA_FRACTION=("FOLD_ABLATION_HELPED", "mean"),
            MEAN_FOLD_DELTA_MSE=("FOLD_DELTA_MSE", "mean"),
        )
    )

    pooled_delta_rows = []
    for name, pred in ablated_oof.items():
        if np.isnan(pred).any():
            raise RuntimeError(f"Incomplete ablation OOF predictions for {name}")
        pooled_delta_rows.append({
            "TARGET": target,
            "RESAMPLE": resample_id,
            "INTERACTION": name,
            "POOLED_DELTA_MSE": float(
                mean_squared_error(y_sub, pred) - mean_squared_error(y_sub, full_oof)
            ),
        })
    pooled_delta = pd.DataFrame(pooled_delta_rows)
    interaction_summary = interaction_summary.merge(
        pooled_delta, on=["TARGET", "RESAMPLE", "INTERACTION"], how="left"
    )
    interaction_summary["SELECTED_IN_RESAMPLE"] = (
        ~interaction_summary["IS_NULL_INTERACTION"].astype(bool)
        & (interaction_summary["MEDIAN_RANK"] <= audit_config.median_rank_max)
        & (interaction_summary["TOP5_FREQUENCY"] >= audit_config.within_interaction_top5_min)
        & (
            interaction_summary["RUN_NULL_MAX_EXCEEDANCE_FREQUENCY"]
            >= audit_config.within_interaction_null_exceed_min
        )
        & (interaction_summary["POOLED_DELTA_MSE"] > 0)
        & (
            interaction_summary["POSITIVE_FOLD_DELTA_FRACTION"]
            >= audit_config.within_interaction_positive_fold_fraction_min
        )
    )

    pooled_r2 = float(r2_score(y_sub, full_oof))
    pooled_mse = float(mean_squared_error(y_sub, full_oof))

    return {
        "main_by_fold": main_by_fold,
        "main_summary": main_summary,
        "interaction_by_fold": interaction_by_fold,
        "interaction_summary": interaction_summary,
        "performance_by_fold": performance_by_fold,
        "pooled_r2": pooled_r2,
        "pooled_mse": pooled_mse,
        "fold_mode": fold_mode,
    }


def wilson_interval(successes: int, total: int, z: float = 1.96) -> tuple[float, float]:
    if total <= 0:
        return float("nan"), float("nan")
    p = successes / total
    denom = 1 + z * z / total
    center = (p + z * z / (2 * total)) / denom
    half = z * sqrt((p * (1 - p) + z * z / (4 * total)) / total) / denom
    return max(0.0, center - half), min(1.0, center + half)


def aggregate_resample_stability(
    summaries: pd.DataFrame,
    item_column: str,
    n_resamples: int,
    stability_min: float,
) -> pd.DataFrame:
    """Aggregate per-resample booleans into selection frequencies and Wilson CIs."""
    if summaries.empty:
        return pd.DataFrame()
    rows = []
    for keys, group in summaries.groupby(["TARGET", item_column], sort=True):
        target, item = keys
        successes = int(group["SELECTED_IN_RESAMPLE"].astype(bool).sum())
        total = int(group["RESAMPLE"].nunique())
        lo, hi = wilson_interval(successes, total)
        rows.append({
            "TARGET": target,
            item_column: item,
            "N_RESAMPLES_OBSERVED": total,
            "N_SELECTED_RESAMPLES": successes,
            "RESAMPLE_SELECTION_FREQUENCY": successes / total if total else np.nan,
            "WILSON_95_LOWER": lo,
            "WILSON_95_UPPER": hi,
            "RESAMPLE_STABLE_V232": bool(
                total == n_resamples and successes / total >= stability_min
            ),
        })
    return pd.DataFrame(rows)
