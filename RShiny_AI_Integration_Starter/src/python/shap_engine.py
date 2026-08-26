from __future__ import annotations

import numpy as np
import pandas as pd
import shap

from sklearn.model_selection import RepeatedKFold
from xgboost import XGBRegressor

from common import (
    encode_features,
    feature_lists,
    load_subject_data,
    save_json,
    table_dir,
)

from xgboost_engine import _params


# =============================================================================
# SHAP CV stability engine
#
# run_mode:
#
#   smoke
#       Fast software/interface validation.
#       Same output files and schemas as full mode.
#
#   full
#       Production repeated-CV SHAP stability analysis.
#
# IMPORTANT:
# SHAP values are calculated only for held-out subjects.
# This is the stability evidence used by AI05 Consensus.
# =============================================================================


def _runtime_settings(cfg: dict) -> dict:
    shap_cfg = cfg.get("shap", {})

    run_mode = str(
        shap_cfg.get("run_mode", "full")
    ).strip().lower()

    if run_mode not in {"smoke", "full"}:
        raise ValueError(
            "shap.run_mode must be either "
            "'smoke' or 'full'. "
            f"Received: {run_mode!r}"
        )

    if run_mode == "smoke":
        defaults = {
            "n_splits": 3,
            "n_repeats": 1,
            "n_estimators": 50,
        }
    else:
        defaults = {
            "n_splits": 5,
            "n_repeats": 10,
            "n_estimators": 300,
        }

    settings = {
        "run_mode": run_mode,
        "random_seed": int(
            shap_cfg.get(
                "random_seed",
                20260704,
            )
        ),
        "n_splits": int(
            shap_cfg.get(
                "n_splits",
                defaults["n_splits"],
            )
        ),
        "n_repeats": int(
            shap_cfg.get(
                "n_repeats",
                defaults["n_repeats"],
            )
        ),
        "n_estimators": int(
            shap_cfg.get(
                "n_estimators",
                defaults["n_estimators"],
            )
        ),
        "n_jobs": int(
            shap_cfg.get(
                "n_jobs",
                -1,
            )
        ),
    }

    if settings["n_splits"] < 2:
        raise ValueError(
            "shap.n_splits must be >= 2."
        )

    if settings["n_repeats"] < 1:
        raise ValueError(
            "shap.n_repeats must be >= 1."
        )

    if settings["n_estimators"] < 1:
        raise ValueError(
            "shap.n_estimators must be >= 1."
        )

    return settings


def run(cfg: dict):
    # -------------------------------------------------------------------------
    # Load subject-level AI data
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
    n_jobs = settings["n_jobs"]

    targets = cfg["ai"]["targets"]

    if len(df) < n_splits:
        raise ValueError(
            "Number of subjects is smaller than "
            f"n_splits ({len(df)} < {n_splits})."
        )

    print("=" * 80)
    print("SHAP CV stability engine")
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

    fold_importance_rows = []
    subject_rows = []
    prediction_rows = []

    ids = df[
        cfg["input"]["id_column"]
    ].to_numpy()

    # -------------------------------------------------------------------------
    # Target loop
    # -------------------------------------------------------------------------

    for target in targets:
        print(f"\nSHAP target: {target}")

        y = (
            df[target]
            .astype(float)
            .to_numpy()
        )

        split_index = 0

        # ---------------------------------------------------------------------
        # Repeated cross-validation
        # ---------------------------------------------------------------------

        for train_idx, test_idx in cv.split(X):
            split_index += 1

            model = XGBRegressor(
                **_params(
                    seed + split_index,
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

            # -----------------------------------------------------------------
            # SHAP is calculated ONLY on held-out subjects.
            # -----------------------------------------------------------------

            explainer = shap.TreeExplainer(
                model
            )

            sv = np.asarray(
                explainer.shap_values(
                    X.iloc[test_idx]
                )
            )

            abs_mean = (
                np.abs(sv)
                .mean(axis=0)
            )

            # -----------------------------------------------------------------
            # Fold-level feature importance
            #
            # Encoded dummy variables are mapped back to the original
            # pharmacometric covariate.
            # -----------------------------------------------------------------

            enc_imp = pd.DataFrame(
                {
                    "ENCODED_FEATURE":
                        X.columns,
                    "ABS_SHAP":
                        abs_mean,
                }
            )

            enc_imp["FEATURE"] = (
                enc_imp[
                    "ENCODED_FEATURE"
                ].map(feature_map)
            )

            agg_imp = (
                enc_imp
                .groupby(
                    "FEATURE",
                    as_index=False,
                )["ABS_SHAP"]
                .sum()
                .sort_values(
                    "ABS_SHAP",
                    ascending=False,
                )
            )

            total = (
                agg_imp[
                    "ABS_SHAP"
                ].sum()
            )

            if total > 0:
                agg_imp[
                    "NORMALIZED_IMPORTANCE"
                ] = (
                    agg_imp["ABS_SHAP"]
                    / total
                )
            else:
                agg_imp[
                    "NORMALIZED_IMPORTANCE"
                ] = 0.0

            agg_imp["RANK"] = np.arange(
                1,
                len(agg_imp) + 1,
            )

            agg_imp["TARGET"] = target
            agg_imp["RUN"] = split_index

            fold_importance_rows.extend(
                agg_imp.to_dict(
                    "records"
                )
            )

            # -----------------------------------------------------------------
            # Subject-level held-out SHAP
            #
            # Aggregate encoded SHAP contributions back to the original
            # covariate for each held-out subject.
            # -----------------------------------------------------------------

            for local_i, row_i in enumerate(
                test_idx
            ):
                feature_shap = {}

                for (
                    encoded_j,
                    encoded_name,
                ) in enumerate(X.columns):

                    original = feature_map[
                        encoded_name
                    ]

                    feature_shap[
                        original
                    ] = (
                        feature_shap.get(
                            original,
                            0.0,
                        )
                        + float(
                            sv[
                                local_i,
                                encoded_j,
                            ]
                        )
                    )

                for feature in predictors:
                    subject_rows.append(
                        {
                            "TARGET":
                                target,
                            "RUN":
                                split_index,
                            "ID":
                                ids[row_i],
                            "FEATURE":
                                feature,
                            "FEATURE_VALUE":
                                df.iloc[
                                    row_i
                                ][feature],
                            "SHAP_VALUE":
                                feature_shap.get(
                                    feature,
                                    0.0,
                                ),
                        }
                    )

                prediction_rows.append(
                    {
                        "TARGET":
                            target,
                        "RUN":
                            split_index,
                        "ID":
                            ids[row_i],
                        "OBSERVED":
                            y[row_i],
                        "PREDICTED":
                            pred[local_i],
                    }
                )

        print(
            f"Completed target: {target}"
        )

    # -------------------------------------------------------------------------
    # CV SHAP stability
    # -------------------------------------------------------------------------

    fold_imp = pd.DataFrame(
        fold_importance_rows
    )

    stability = (
        fold_imp
        .groupby(
            [
                "TARGET",
                "FEATURE",
            ],
            as_index=False,
        )
        .agg(
            MEAN_ABS_SHAP=(
                "ABS_SHAP",
                "mean",
            ),
            MEAN_NORMALIZED_IMPORTANCE=(
                "NORMALIZED_IMPORTANCE",
                "mean",
            ),
            MEDIAN_RANK=(
                "RANK",
                "median",
            ),
            SD_RANK=(
                "RANK",
                "std",
            ),
            TOP3_FREQUENCY=(
                "RANK",
                lambda x: float(
                    np.mean(x <= 3)
                ),
            ),
            TOP5_FREQUENCY=(
                "RANK",
                lambda x: float(
                    np.mean(x <= 5)
                ),
            ),
            TOP10_FREQUENCY=(
                "RANK",
                lambda x: float(
                    np.mean(x <= 10)
                ),
            ),
            SD_NORMALIZED_IMPORTANCE=(
                "NORMALIZED_IMPORTANCE",
                "std",
            ),
        )
    )

    stability["IMPORTANCE_CV"] = (
        stability[
            "SD_NORMALIZED_IMPORTANCE"
        ]
        /
        stability[
            "MEAN_NORMALIZED_IMPORTANCE"
        ].replace(
            0,
            np.nan,
        )
    )

    stability["CV_SHAP_RANK"] = (
        stability
        .groupby("TARGET")[
            "MEAN_ABS_SHAP"
        ]
        .rank(
            method="dense",
            ascending=False,
        )
        .astype(int)
    )

    # -------------------------------------------------------------------------
    # Frozen SHAP consensus eligibility rules
    # -------------------------------------------------------------------------

    stability[
        "ELIGIBLE_FOR_CONSENSUS"
    ] = (
        (
            stability[
                "TOP5_FREQUENCY"
            ] >= 0.50
        )
        &
        (
            stability[
                "MEDIAN_RANK"
            ] <= 5
        )
        &
        (
            stability[
                "MEAN_NORMALIZED_IMPORTANCE"
            ] >= 0.05
        )
        &
        (
            stability[
                "IMPORTANCE_CV"
            ]
            .fillna(np.inf)
            <= 1.00
        )
    )

    stability[
        "EVIDENCE_CLASS"
    ] = np.where(
        stability[
            "ELIGIBLE_FOR_CONSENSUS"
        ],
        "STABLE",
        "UNSTABLE",
    )

    # -------------------------------------------------------------------------
    # Average repeated held-out SHAP values per subject
    # -------------------------------------------------------------------------

    subject_df = pd.DataFrame(
        subject_rows
    )

    subject_avg = (
        subject_df
        .groupby(
            [
                "TARGET",
                "ID",
                "FEATURE",
            ],
            as_index=False,
        )
        .agg(
            FEATURE_VALUE=(
                "FEATURE_VALUE",
                "first",
            ),
            SHAP_VALUE=(
                "SHAP_VALUE",
                "mean",
            ),
        )
    )

    # -------------------------------------------------------------------------
    # Simple held-out SHAP relationship suggestions
    # -------------------------------------------------------------------------

    relationship_rows = []

    for (
        target,
        feature,
    ), g in subject_avg.groupby(
        [
            "TARGET",
            "FEATURE",
        ]
    ):
        numeric_x = pd.to_numeric(
            g.FEATURE_VALUE,
            errors="coerce",
        )

        if (
            numeric_x.notna().sum() >= 5
            and numeric_x.nunique() > 2
        ):
            corr = numeric_x.corr(
                g.SHAP_VALUE,
                method="spearman",
            )

            if (
                pd.notna(corr)
                and abs(corr) >= 0.5
            ):
                suggestion = (
                    "approximately monotonic"
                )
            else:
                suggestion = (
                    "weak_or_complex"
                )

        else:
            corr = np.nan
            suggestion = (
                "categorical_or_discrete"
            )

        relationship_rows.append(
            {
                "TARGET":
                    target,
                "FEATURE":
                    feature,
                "SPEARMAN_FEATURE_SHAP":
                    corr,
                "RELATIONSHIP_SUGGESTION":
                    suggestion,
            }
        )

    # -------------------------------------------------------------------------
    # Outputs
    # -------------------------------------------------------------------------

    out = table_dir(
        cfg,
        "03_SHAP",
    )

    stability.sort_values(
        [
            "TARGET",
            "CV_SHAP_RANK",
        ]
    ).to_csv(
        out
        / "shap_cv_stability_summary.csv",
        index=False,
    )

    stability[
        stability[
            "ELIGIBLE_FOR_CONSENSUS"
        ]
    ].to_csv(
        out
        / "shap_eligible_covariates_for_consensus.csv",
        index=False,
    )

    subject_avg.to_csv(
        out
        / "shap_oof_subject_values.csv",
        index=False,
    )

    pd.DataFrame(
        relationship_rows
    ).to_csv(
        out
        / "shap_oof_relationship_suggestions.csv",
        index=False,
    )

    pd.DataFrame(
        prediction_rows
    ).to_csv(
        out
        / "shap_cv_predictions.csv",
        index=False,
    )

    # -------------------------------------------------------------------------
    # Configuration / audit manifest
    # -------------------------------------------------------------------------

    save_json(
        {
            "run_mode":
                run_mode,
            "smoke_mode":
                run_mode == "smoke",
            "scientific_status": (
                "SOFTWARE_SMOKE_TEST"
                if run_mode == "smoke"
                else "FULL_ANALYSIS"
            ),
            "random_seed":
                seed,
            "n_splits":
                n_splits,
            "n_repeats":
                n_repeats,
            "n_estimators":
                n_estimators,
            "subjects":
                int(len(df)),
            "encoded_feature_count":
                int(X.shape[1]),
            "targets":
                targets,
            "predictors":
                predictors,
            "continuous":
                continuous,
            "categorical":
                categorical,
            "eligibility_rules": {
                "top5_frequency_min":
                    0.50,
                "median_rank_max":
                    5,
                "mean_normalized_importance_min":
                    0.05,
                "importance_cv_max":
                    1.00,
            },
        },
        out.parent
        / "shap_cv_configuration.json",
    )

    print()
    print("=" * 80)
    print("SHAP complete")
    print(f"Run mode: {run_mode}")
    print(f"Output: {out}")

    if run_mode == "smoke":
        print(
            "Scientific interpretation: "
            "NOT FOR FINAL INFERENCE"
        )

    print("=" * 80)
