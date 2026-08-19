"""SGNN V2.4 conditional population-stability audit.

V2.4 preserves the completed V2.3.2 interaction-resampling decision and changes
only the main-effect population-stability stage.

Key principles
--------------
1. V2.3.2 validated interactions are frozen inputs. V2.4 does not rediscover or
   retune interactions.
2. The same deterministic 20 x 80% subject-composition audit used in V2.3.2 is
   reused for direct comparability.
3. When a V2.3.2 interaction is validated, its parents and product are forced
   open and unpenalized inside each subject resample. Remaining covariates are
   screened with the V2.2-style stochastic gates.
4. When no interaction is validated, the audit reduces to the ordinary V2.2
   main-effect resampling audit.
5. V2.4 is filter-only for main effects: it cannot promote a feature that was
   not a V2.3.1 final candidate. Stable interaction parents are retained by
   strong hierarchy.
6. Final population evidence is reported as ROBUST / UNCERTAIN / NOT_CANDIDATE
   rather than forcing every V2.3.1 candidate into a binary answer. ROBUST is
   the only tier counted as final selected support.

The 70% robust cutoff, 20 resamples, 80% subject fraction, fixed lambda 0.05,
and within-resample rank/null rules are inherited unchanged from V2.3.2.
"""

from __future__ import annotations

from dataclasses import asdict, dataclass
from typing import Iterable, Sequence

import numpy as np
import pandas as pd
import torch
from sklearn.metrics import mean_squared_error, r2_score

from sgnn_v22_frozen_core import SGNNV22Config, train_sgnn_v22
from sgnn_v231_core import SGNNV231ConditionalConfig, train_conditional_sgnn_v231
from sgnn_v232_core import outer_splits


@dataclass(frozen=True)
class SGNNV24AuditConfig:
    n_resamples: int = 20
    subject_fraction: float = 0.80
    n_folds: int = 5
    fixed_lambda: float = 0.05
    resample_stability_min: float = 0.70
    within_main_top5_min: float = 0.60
    within_main_null_exceed_min: float = 0.60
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
        ]:
            if not 0 <= value <= 1:
                raise ValueError("frequency thresholds must be in [0, 1]")

    def to_dict(self) -> dict:
        return asdict(self)


def _rank_desc(values: np.ndarray) -> np.ndarray:
    return pd.Series(values).rank(method="min", ascending=False).to_numpy(dtype=float)


def run_v24_main_resample_audit(
    *,
    df_sub: pd.DataFrame,
    X_sub: pd.DataFrame,
    target: str,
    continuous_columns: Iterable[str],
    null_features: Sequence[str],
    validated_interactions: Sequence[str],
    resample_id: int,
    audit_config: SGNNV24AuditConfig,
    main_config: SGNNV22Config,
    conditional_config: SGNNV231ConditionalConfig,
    device: torch.device | str,
) -> dict[str, pd.DataFrame | float | str | list[str]]:
    """Run one V2.4 main-effect population audit on one subject composition.

    If validated_interactions is non-empty, the audit is interaction-conditioned:
    parents and products are forced open and only remaining features receive gates.
    Otherwise it is the ordinary V2.2 main-effect audit.
    """
    audit_config.validate()
    y_sub = df_sub[target].reset_index(drop=True)
    X_sub = X_sub.reset_index(drop=True)
    df_sub = df_sub.reset_index(drop=True)
    null_set = set(null_features)

    splits, fold_mode = outer_splits(
        df_sub,
        audit_config.n_folds,
        seed=audit_config.resample_seed_base + 1000 + resample_id,
    )

    gate_rows: list[dict] = []
    performance_rows: list[dict] = []
    oof = np.full(len(df_sub), np.nan, dtype=float)
    forced_parent_union: set[str] = set()

    for fold_index, (train_idx, test_idx) in enumerate(splits, start=1):
        network_seed = audit_config.network_seed_base + fold_index
        X_train = X_sub.iloc[train_idx].reset_index(drop=True)
        X_test = X_sub.iloc[test_idx].reset_index(drop=True)
        y_train = y_sub.iloc[train_idx].reset_index(drop=True)
        y_test = y_sub.iloc[test_idx].reset_index(drop=True)

        if validated_interactions:
            result = train_conditional_sgnn_v231(
                X_train,
                y_train,
                X_test,
                y_test,
                continuous_columns=continuous_columns,
                validated_interactions=list(validated_interactions),
                seed=network_seed,
                lambda_gate=audit_config.fixed_lambda,
                config=conditional_config,
                device=device,
            )
            feature_names = list(result["gated_feature_names"])
            forced_parents = list(result["forced_parent_features"])
            forced_parent_union.update(forced_parents)
            audit_mode = "interaction_conditioned"
        else:
            result = train_sgnn_v22(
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
            feature_names = list(X_train.columns)
            forced_parents = []
            audit_mode = "main_only"

        predictions = np.asarray(result["predictions"], dtype=float)
        oof[test_idx] = predictions
        scores = np.asarray(result["gate_scores"], dtype=float)
        ranks = _rank_desc(scores)

        null_mask = np.array([name in null_set for name in feature_names], dtype=bool)
        if not null_mask.any():
            raise RuntimeError("No artificial null feature remains in the gated feature set.")
        null_max = float(np.max(scores[null_mask]))

        for name, score, rank in zip(feature_names, scores, ranks):
            gate_rows.append({
                "TARGET": target,
                "RESAMPLE": resample_id,
                "FOLD": fold_index,
                "FEATURE": name,
                "GATE_SCORE": float(score),
                "RANK": float(rank),
                "TOP5": bool(rank <= 5),
                "IS_NULL_FEATURE": bool(name in null_set),
                "RUN_NULL_MAX": null_max,
                "EXCEEDS_RUN_NULL_MAX": bool(score > null_max),
                "AUDIT_MODE": audit_mode,
                "VALIDATED_INTERACTIONS": ";".join(validated_interactions) if validated_interactions else "None",
            })

        performance_rows.append({
            "TARGET": target,
            "RESAMPLE": resample_id,
            "FOLD": fold_index,
            "AUDIT_MODE": audit_mode,
            "VALIDATED_INTERACTIONS": ";".join(validated_interactions) if validated_interactions else "None",
            "N_FORCED_PARENTS": len(forced_parents),
            "FORCED_PARENTS": ";".join(forced_parents) if forced_parents else "None",
            "FOLD_MSE": float(mean_squared_error(y_test, predictions)),
            "PREDICTOR_SELECTED_EPOCH": int(result["predictor_selected_epoch"]),
        })

    if np.isnan(oof).any():
        raise RuntimeError("Incomplete OOF predictions in V2.4 main resample audit")

    by_fold = pd.DataFrame(gate_rows)
    performance_by_fold = pd.DataFrame(performance_rows)
    summary = (
        by_fold.groupby(
            ["TARGET", "RESAMPLE", "FEATURE", "IS_NULL_FEATURE", "AUDIT_MODE"],
            as_index=False,
        )
        .agg(
            MEDIAN_RANK=("RANK", "median"),
            TOP5_FREQUENCY=("TOP5", "mean"),
            RUN_NULL_MAX_EXCEEDANCE_FREQUENCY=("EXCEEDS_RUN_NULL_MAX", "mean"),
            MEAN_GATE_SCORE=("GATE_SCORE", "mean"),
        )
    )
    summary["SELECTED_IN_RESAMPLE"] = (
        ~summary["IS_NULL_FEATURE"].astype(bool)
        & (summary["MEDIAN_RANK"] <= audit_config.median_rank_max)
        & (summary["TOP5_FREQUENCY"] >= audit_config.within_main_top5_min)
        & (
            summary["RUN_NULL_MAX_EXCEEDANCE_FREQUENCY"]
            >= audit_config.within_main_null_exceed_min
        )
    )

    return {
        "by_fold": by_fold,
        "summary": summary,
        "performance_by_fold": performance_by_fold,
        "pooled_r2": float(r2_score(y_sub, oof)),
        "pooled_mse": float(mean_squared_error(y_sub, oof)),
        "fold_mode": fold_mode,
        "audit_mode": "interaction_conditioned" if validated_interactions else "main_only",
        "forced_parent_features": sorted(forced_parent_union),
    }


def aggregate_v24_main_stability(
    summaries: pd.DataFrame,
    n_resamples: int,
    stability_min: float,
) -> pd.DataFrame:
    """Aggregate per-resample V2.4 main selections into population stability."""
    if summaries.empty:
        return pd.DataFrame()
    rows: list[dict] = []
    for (target, feature), group in summaries.groupby(["TARGET", "FEATURE"], sort=True):
        total = int(group["RESAMPLE"].nunique())
        selected = int(group["SELECTED_IN_RESAMPLE"].astype(bool).sum())
        frequency = selected / total if total else np.nan
        rows.append({
            "TARGET": target,
            "FEATURE": feature,
            "N_RESAMPLES_OBSERVED": total,
            "N_SELECTED_RESAMPLES": selected,
            "RESAMPLE_SELECTION_FREQUENCY": frequency,
            "RESAMPLE_STABLE_V24": bool(
                total == n_resamples and frequency >= stability_min
            ),
            "MEAN_MEDIAN_RANK": float(group["MEDIAN_RANK"].mean()),
            "MEAN_TOP5_FREQUENCY": float(group["TOP5_FREQUENCY"].mean()),
            "MEAN_NULL_EXCEEDANCE_FREQUENCY": float(
                group["RUN_NULL_MAX_EXCEEDANCE_FREQUENCY"].mean()
            ),
        })
    return pd.DataFrame(rows)


def classify_v24_population_evidence(
    *,
    v231_final: pd.DataFrame,
    v231_target_signal: pd.DataFrame,
    v232_interaction_filter: pd.DataFrame,
    main_stability: pd.DataFrame,
    true_features: dict[str, set[str]],
) -> tuple[pd.DataFrame, pd.DataFrame]:
    """Create robust/uncertain population-evidence tiers and validation metrics.

    ROBUST is the only binary final-selected tier. V2.3.1 candidates that do not
    reach population stability are retained as UNCERTAIN rather than being silently
    equated with known null covariates.
    """
    signal_map = dict(zip(
        v231_target_signal["TARGET"],
        v231_target_signal["TARGET_HAS_PREDICTIVE_SIGNAL"].astype(bool),
    ))

    stable_parent_map: dict[str, set[str]] = {}
    for target in v231_final["TARGET"].unique():
        stable_parent_map[target] = set()
        stable = v232_interaction_filter.loc[
            v232_interaction_filter["TARGET"].eq(target)
            & v232_interaction_filter["V232_VALIDATED_INTERACTION"].astype(bool),
            "INTERACTION",
        ].tolist()
        for name in stable:
            left, right = name.split("__X__")
            stable_parent_map[target].update([left, right])

    rows: list[dict] = []
    for row in v231_final.itertuples(index=False):
        target = row.TARGET
        feature = row.FEATURE
        v231_selected = bool(row.FINAL_SELECTED_V231)
        target_signal = bool(signal_map.get(target, False))
        is_parent = feature in stable_parent_map.get(target, set())

        m = main_stability.loc[
            main_stability["TARGET"].eq(target)
            & main_stability["FEATURE"].eq(feature)
        ]
        if m.empty:
            freq = np.nan
            stable_main = False
            n_selected = 0
        else:
            freq = float(m.iloc[0]["RESAMPLE_SELECTION_FREQUENCY"])
            stable_main = bool(m.iloc[0]["RESAMPLE_STABLE_V24"])
            n_selected = int(m.iloc[0]["N_SELECTED_RESAMPLES"])

        if not target_signal:
            status = "REJECTED_NO_TARGET_SIGNAL"
            final_selected = False
        elif is_parent:
            status = "ROBUST_INTERACTION_PARENT"
            final_selected = True
        elif v231_selected and stable_main:
            status = "ROBUST_MAIN"
            final_selected = True
        elif v231_selected:
            status = "UNCERTAIN_V231_CANDIDATE"
            final_selected = False
        else:
            status = "NOT_V231_CANDIDATE"
            final_selected = False

        rows.append({
            "TARGET": target,
            "FEATURE": feature,
            "IS_TRUE_EFFECT": feature in true_features.get(target, set()),
            "V231_FINAL_SELECTED": v231_selected,
            "MAIN_RESAMPLE_SELECTION_FREQUENCY_V24": freq,
            "MAIN_N_SELECTED_RESAMPLES_V24": n_selected,
            "MAIN_RESAMPLE_STABLE_V24": stable_main,
            "IS_PARENT_OF_V232_VALIDATED_INTERACTION": is_parent,
            "TARGET_HAS_PREDICTIVE_SIGNAL_V231": target_signal,
            "POPULATION_EVIDENCE_STATUS_V24": status,
            "FINAL_SELECTED_V24": final_selected,
        })

    final = pd.DataFrame(rows)
    metrics: list[dict] = []
    for target in final["TARGET"].unique():
        t = final.loc[final["TARGET"].eq(target)].copy()
        truth = t["IS_TRUE_EFFECT"].astype(bool)
        robust = t["FINAL_SELECTED_V24"].astype(bool)
        uncertain = t["POPULATION_EVIDENCE_STATUS_V24"].eq("UNCERTAIN_V231_CANDIDATE")
        tp = int((truth & robust).sum())
        fp = int((~truth & robust).sum())
        fn = int((truth & ~robust).sum())
        robust_names = sorted(t.loc[robust, "FEATURE"].tolist())
        uncertain_names = sorted(t.loc[uncertain, "FEATURE"].tolist())
        true_names = sorted(t.loc[truth, "FEATURE"].tolist())
        covered = robust | uncertain
        true_covered = int((truth & covered).sum())
        metrics.append({
            "TARGET": target,
            "ROBUST_TP": tp,
            "ROBUST_FP": fp,
            "ROBUST_FN": fn,
            "ROBUST_SENSITIVITY": tp / (tp + fn) if (tp + fn) else np.nan,
            "ROBUST_PRECISION": tp / (tp + fp) if (tp + fp) else np.nan,
            "ROBUST_EXACT_SUPPORT_RECOVERY": robust_names == true_names,
            "TRUE_FEATURE_COVERAGE_ROBUST_OR_UNCERTAIN": true_covered / len(true_names) if true_names else np.nan,
            "N_UNCERTAIN": int(uncertain.sum()),
            "N_UNCERTAIN_TRUE": int((uncertain & truth).sum()),
            "N_UNCERTAIN_FALSE": int((uncertain & ~truth).sum()),
            "ROBUST_FEATURES": ";".join(robust_names) if robust_names else "None",
            "UNCERTAIN_FEATURES": ";".join(uncertain_names) if uncertain_names else "None",
            "TRUE_FEATURES": ";".join(true_names) if true_names else "None",
        })

    return final, pd.DataFrame(metrics)
