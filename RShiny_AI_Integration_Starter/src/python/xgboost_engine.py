from __future__ import annotations

import numpy as np
import pandas as pd

from sklearn.inspection import permutation_importance
from sklearn.metrics import (
    mean_absolute_error,
    mean_squared_error,
    r2_score,
)
from sklearn.model_selection import RepeatedKFold
from xgboost import XGBRegressor

from common import (
    encode_features,
    feature_lists,
    load_subject_data,
    save_json,
    table_dir,
)


# =============================================================================
# XGBoost engine
#
# run_mode:
#
#   smoke
#       Fast software/interface test.
#       Same output files and schemas as full mode.
#
#   full
#       Production analysis matching the validated notebook workflow.
#
# Scientific outputs are not interpreted differently based on run mode.
# Smoke results are for pipeline validation only.
# =============================================================================


def _params(
    seed: int,
    n_estimators: int = 300,
    n_jobs: int = -1,
):
    return dict(
        objective="reg:squarederror",
        n_estimators=n_estimators,
        learning_rate=0.03,
        max_depth=2,
        min_child_weight=3,
        subsample=0.80,
        colsample_bytree=0.80,
        reg_alpha=0.10,
        reg_lambda=1.00,
        random_state=seed,
        n_jobs=n_jobs,
        verbosity=0,
    )


def _runtime_settings(cfg: dict) -> dict:
    xgb_cfg = cfg.get("xgboost", {})

    run_mode = str(
        xgb_cfg.get("run_mode", "full")
    ).strip().lower()

    if run_mode not in {"smoke", "full"}:
        raise ValueError(
            "xgboost.run_mode must be either "
            "'smoke' or 'full'. "
            f"Received: {run_mode!r}"
        )

    if run_mode == "smoke":
        defaults = {
            "n_splits": 3,
            "n_repeats": 1,
            "n_estimators": 50,
            "permutation_repeats": 5,
        }
    else:
        defaults = {
            "n_splits": 5,
            "n_repeats": 10,
            "n_estimators": 300,
            "permutation_repeats": 50,
        }

    settings = {
        "run_mode": run_mode,
        "random_seed": int(
            xgb_cfg.get(
                "random_seed",
                20260704,
            )
        ),
        "n_splits": int(
            xgb_cfg.get(
                "n_splits",
                defaults["n_splits"],
            )
        ),
        "n_repeats": int(
            xgb_cfg.get(
                "n_repeats",
                defaults["n_repeats"],
            )
        ),
        "n_estimators": int(
            xgb_cfg.get(
                "n_estimators",
                defaults["n_estimators"],
            )
        ),
        "permutation_repeats": int(
            xgb_cfg.get(
                "permutation_repeats",
                defaults["permutation_repeats"],
            )
        ),
        "n_jobs": int(
            xgb_cfg.get(
                "n_jobs",
                -1,
            )
        ),
    }

    if settings["n_splits"] < 2:
        raise ValueError(
            "xgboost.n_splits must be >= 2."
        )

    if settings["n_repeats"] < 1:
        raise ValueError(
            "xgboost.n_repeats must be >= 1."
        )

    if settings["n_estimators"] < 1:
        raise ValueError(
            "xgboost.n_estimators must be >= 1."
        )

    if settings["permutation_repeats"] < 1:
        raise ValueError(
            "xgboost.permutation_repeats must be >= 1."
        )

    return settings


def run(cfg: dict):
    # -------------------------------------------------------------------------
    # Load data and configuration
    # -------------------------------------------------------------------------

    df = load_subject_data(cfg)

    continuous, categorical, predictors = feature_lists(
        cfg
    )

    X, feature_map = encode_features(
        df,
        continuous,
        categorical,
    )

    settings = _runtime_settings(cfg)

    run_mode = settings["run_mode"]
    seed = settings["random_seed"]
    n_splits = settings["n_splits"]
    n_repeats = settings["n_repeats"]
    n_estimators = settings["n_estimators"]
    permutation_repeats = settings[
        "permutation_repeats"
    ]
    n_jobs = settings["n_jobs"]

    targets = cfg["ai"]["targets"]

    if len(df) < n_splits:
        raise ValueError(
            "Number of subjects is smaller than "
            f"n_splits ({len(df)} < {n_splits})."
        )

    print("=" * 80)
    print("XGBoost engine")
    print(f"Run mode: {run_mode}")
    print(f"Subjects: {len(df)}")
    print(f"Encoded predictors: {X.shape[1]}")
    print(f"Targets: {targets}")
    print(
        "CV: "
        f"{n_splits} folds x "
        f"{n_repeats} repeat(s)"
    )
    print(f"Trees per model: {n_estimators}")
    print(
        "Permutation repeats: "
        f"{permutation_repeats}"
    )

    if run_mode == "smoke":
        print(
            "NOTE: SMOKE MODE is for software/pipeline "
            "validation only."
        )

    print("=" * 80)

    cv = RepeatedKFold(
        n_splits=n_splits,
        n_repeats=n_repeats,
        random_state=seed,
    )

    fold_rows = []
    oof_rows = []
    gain_rows = []
    perm_rows = []

    ids = df[
        cfg["input"]["id_column"]
    ].to_numpy()

    # -------------------------------------------------------------------------
    # Target loop
    # -------------------------------------------------------------------------

    for target in targets:
        print(f"\nXGBoost target: {target}")

        y = (
            df[target]
            .astype(float)
            .to_numpy()
        )

        pred_sum = np.zeros(
            len(df),
            dtype=float,
        )

        pred_count = np.zeros(
            len(df),
            dtype=int,
        )

        fold_index = 0

        # ---------------------------------------------------------------------
        # Repeated CV
        # ---------------------------------------------------------------------

        for train_idx, test_idx in cv.split(X):
            fold_index += 1

            model = XGBRegressor(
                **_params(
                    seed + fold_index,
                    n_estimators=n_estimators,
                    n_jobs=n_jobs,
                )
            )

            model.fit(
                X.iloc[train_idx],
                y[train_idx],
            )

            pred = model.predict(
                X.iloc[test_idx]
            )

            pred_sum[test_idx] += pred
            pred_count[test_idx] += 1

            fold_rows.append(
                {
                    "TARGET": target,
                    "RUN": fold_index,
                    "RMSE": float(
                        np.sqrt(
                            mean_squared_error(
                                y[test_idx],
                                pred,
                            )
                        )
                    ),
                    "MAE": float(
                        mean_absolute_error(
                            y[test_idx],
                            pred,
                        )
                    ),
                    "R2": float(
                        r2_score(
                            y[test_idx],
                            pred,
                        )
                    ),
                }
            )

        # ---------------------------------------------------------------------
        # OOF predictions
        # ---------------------------------------------------------------------

        oof = (
            pred_sum
            / np.maximum(
                pred_count,
                1,
            )
        )

        for sid, obs, pred in zip(
            ids,
            y,
            oof,
        ):
            oof_rows.append(
                {
                    "TARGET": target,
                    "ID": sid,
                    "OBSERVED": obs,
                    "PREDICTED_MEAN": pred,
                    "RESIDUAL": obs - pred,
                }
            )

        # ---------------------------------------------------------------------
        # Final full-data model
        #
        # Retained for compatibility with the validated notebook workflow.
        # Gain and permutation importance are exploratory/full-data outputs.
        # ---------------------------------------------------------------------

        final_model = XGBRegressor(
            **_params(
                seed,
                n_estimators=n_estimators,
                n_jobs=n_jobs,
            )
        )

        final_model.fit(
            X,
            y,
        )

        # ---------------------------------------------------------------------
        # Gain importance
        # ---------------------------------------------------------------------

        booster_gain = (
            final_model
            .get_booster()
            .get_score(
                importance_type="gain"
            )
        )

        # XGBoost preserves pandas DataFrame feature names.
        # Older/array-based XGBoost workflows may instead use f0, f1, ...
        # Support both forms so gain importance cannot silently become zero.
        encoded_gain = pd.DataFrame(
            {
                "ENCODED_FEATURE": list(
                    X.columns
                ),
                "GAIN": [
                    float(
                        booster_gain.get(
                            str(encoded_name),
                            booster_gain.get(
                                f"f{i}",
                                0.0,
                            ),
                        )
                    )
                    for i, encoded_name
                    in enumerate(X.columns)
                ],
            }
        )

        if booster_gain and encoded_gain["GAIN"].sum() <= 0:
            raise RuntimeError(
                "XGBoost reported split-gain entries, but none "
                "could be mapped back to encoded feature names."
            )

        encoded_gain["FEATURE"] = (
            encoded_gain[
                "ENCODED_FEATURE"
            ].map(feature_map)
        )

        agg_gain = (
            encoded_gain
            .groupby(
                "FEATURE",
                as_index=False,
            )["GAIN"]
            .sum()
        )

        total_gain = (
            agg_gain["GAIN"].sum()
        )

        if total_gain > 0:
            agg_gain[
                "GAIN_NORMALIZED"
            ] = (
                agg_gain["GAIN"]
                / total_gain
            )
        else:
            agg_gain[
                "GAIN_NORMALIZED"
            ] = 0.0

        agg_gain["TARGET"] = target

        gain_rows.extend(
            agg_gain[
                [
                    "TARGET",
                    "FEATURE",
                    "GAIN",
                    "GAIN_NORMALIZED",
                ]
            ].to_dict("records")
        )

        # ---------------------------------------------------------------------
        # Permutation importance
        #
        # Same output contract in smoke and full mode.
        # Only number of repeats changes.
        # ---------------------------------------------------------------------

        perm = permutation_importance(
            final_model,
            X,
            y,
            scoring=(
                "neg_root_mean_squared_error"
            ),
            n_repeats=permutation_repeats,
            random_state=seed,
            n_jobs=n_jobs,
        )

        enc_perm = pd.DataFrame(
            {
                "ENCODED_FEATURE": list(
                    X.columns
                ),
                "IMPORTANCE_MEAN":
                    perm.importances_mean,
                "IMPORTANCE_SD":
                    perm.importances_std,
            }
        )

        enc_perm["FEATURE"] = (
            enc_perm[
                "ENCODED_FEATURE"
            ].map(feature_map)
        )

        agg_perm = (
            enc_perm
            .groupby(
                "FEATURE",
                as_index=False,
            )
            .agg(
                IMPORTANCE_MEAN=(
                    "IMPORTANCE_MEAN",
                    "sum",
                ),
                IMPORTANCE_SD=(
                    "IMPORTANCE_SD",
                    lambda s: float(
                        np.sqrt(
                            np.square(s).sum()
                        )
                    ),
                ),
            )
        )

        agg_perm["TARGET"] = target

        perm_rows.extend(
            agg_perm[
                [
                    "TARGET",
                    "FEATURE",
                    "IMPORTANCE_MEAN",
                    "IMPORTANCE_SD",
                ]
            ].to_dict("records")
        )

        print(
            f"Completed target: {target}"
        )

    # -------------------------------------------------------------------------
    # Outputs
    # -------------------------------------------------------------------------

    out = table_dir(
        cfg,
        "02_XGBoost",
    )

    pd.DataFrame(
        fold_rows
    ).to_csv(
        out / "metrics_by_fold.csv",
        index=False,
    )

    oof_df = pd.DataFrame(
        oof_rows
    )

    oof_df.to_csv(
        out / "out_of_fold_predictions.csv",
        index=False,
    )

    overall = (
        oof_df
        .groupby("TARGET")
        .apply(
            lambda g: pd.Series(
                {
                    "RMSE": np.sqrt(
                        mean_squared_error(
                            g.OBSERVED,
                            g.PREDICTED_MEAN,
                        )
                    ),
                    "MAE": mean_absolute_error(
                        g.OBSERVED,
                        g.PREDICTED_MEAN,
                    ),
                    "R2": r2_score(
                        g.OBSERVED,
                        g.PREDICTED_MEAN,
                    ),
                }
            ),
            include_groups=False,
        )
        .reset_index()
    )

    overall.to_csv(
        out / "overall_oof_metrics.csv",
        index=False,
    )

    gain_df = pd.DataFrame(
        gain_rows
    ).sort_values(
        [
            "TARGET",
            "GAIN_NORMALIZED",
        ],
        ascending=[
            True,
            False,
        ],
    )

    gain_df.to_csv(
        out / "xgboost_gain_importance.csv",
        index=False,
    )

    perm_df = pd.DataFrame(
        perm_rows
    ).sort_values(
        [
            "TARGET",
            "IMPORTANCE_MEAN",
        ],
        ascending=[
            True,
            False,
        ],
    )

    perm_df.to_csv(
        out / "permutation_importance.csv",
        index=False,
    )

    # -------------------------------------------------------------------------
    # Manifest/configuration
    # -------------------------------------------------------------------------

    save_json(
        {
            "run_mode": run_mode,
            "smoke_mode": (
                run_mode == "smoke"
            ),
            "targets": targets,
            "predictors": predictors,
            "continuous": continuous,
            "categorical": categorical,
            "encoded_feature_count": int(
                X.shape[1]
            ),
            "subjects": int(
                len(df)
            ),
            "cv": {
                "n_splits": n_splits,
                "n_repeats": n_repeats,
                "total_fits_per_target": (
                    n_splits
                    * n_repeats
                ),
            },
            "permutation_repeats":
                permutation_repeats,
            "parameters": _params(
                seed,
                n_estimators=n_estimators,
                n_jobs=n_jobs,
            ),
            "scientific_status": (
                "SOFTWARE_SMOKE_TEST"
                if run_mode == "smoke"
                else "FULL_ANALYSIS"
            ),
        },
        out.parent
        / "xgboost_configuration.json",
    )

    print()
    print("=" * 80)
    print("XGBoost complete")
    print(f"Run mode: {run_mode}")
    print(f"Output: {out}")

    if run_mode == "smoke":
        print(
            "Scientific interpretation: "
            "NOT FOR FINAL INFERENCE"
        )

    print("=" * 80)
