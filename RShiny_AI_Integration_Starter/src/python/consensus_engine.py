from __future__ import annotations

import numpy as np
import pandas as pd

from common import save_json, table_dir


def _read(path):
    if not path.exists():
        raise FileNotFoundError(path)
    return pd.read_csv(path)


def _as_bool(series):
    if pd.api.types.is_bool_dtype(series):
        return series.fillna(False)

    return (
        series
        .fillna(False)
        .astype(str)
        .str.strip()
        .str.lower()
        .isin(
            [
                "true",
                "1",
                "yes",
                "y",
            ]
        )
    )


def _combine_text(series):
    values = []

    for value in series:
        if pd.isna(value):
            continue

        value = str(value).strip()

        if value and value not in values:
            values.append(value)

    return "|".join(values)


def _best_evidence(series):
    values = {
        str(x).strip().upper()
        for x in series
        if pd.notna(x)
    }

    for value in [
        "ROBUST",
        "STABLE",
        "UNCERTAIN",
        "NOT_SUPPORTED",
    ]:
        if value in values:
            return value

    if values:
        return sorted(values)[0]

    return ""


def _prepare_sgnn_v3(sgnn_dir):
    """
    Convert SGNN V3 final evidence into the source-level consensus contract.

    Critical rules:

    1. MAIN effects are normalized to SOURCE_FEATURE so categorical encoded
       levels can align with XGBoost/SHAP source-variable evidence.

    2. ROBUST_INTERACTION_PARENT does NOT count as independent SGNN main
       support.

    3. INTERACTION effects remain explicit and are never decomposed into
       fake main-effect votes.
    """

    path = (
        sgnn_dir
        / "sgnn_v3_final_evidence.csv"
    )

    sgnn = _read(path).copy()

    required = [
        "TARGET",
        "FEATURE",
        "FEATURE_TYPE",
        "EVIDENCE_CLASS",
        "SUPPORT",
    ]

    missing = [
        c for c in required
        if c not in sgnn.columns
    ]

    if missing:
        raise ValueError(
            "SGNN V3 final evidence missing "
            f"required columns: {missing}"
        )

    sgnn["FEATURE_TYPE"] = (
        sgnn["FEATURE_TYPE"]
        .fillna("MAIN")
        .astype(str)
        .str.upper()
    )

    sgnn["SGNN_RAW_SUPPORT"] = _as_bool(
        sgnn["SUPPORT"]
    )

    if "TARGET_HAS_PREDICTIVE_SIGNAL" in sgnn.columns:
        sgnn["TARGET_SIGNAL"] = _as_bool(
            sgnn[
                "TARGET_HAS_PREDICTIVE_SIGNAL"
            ]
        )
    else:
        sgnn["TARGET_SIGNAL"] = True

    if "V3_STATUS_DETAIL" in sgnn.columns:
        status = (
            sgnn["V3_STATUS_DETAIL"]
            .fillna("")
            .astype(str)
            .str.upper()
        )
    else:
        status = pd.Series(
            "",
            index=sgnn.index,
        )

    evidence = (
        sgnn["EVIDENCE_CLASS"]
        .fillna("")
        .astype(str)
        .str.upper()
    )

    # -----------------------------------------------------------------
    # Independent MAIN support
    #
    # A robust interaction parent is explicitly NOT a robust main effect.
    # -----------------------------------------------------------------

    sgnn["SGNN_INDEPENDENT_MAIN_SUPPORT"] = (
        sgnn["FEATURE_TYPE"].eq("MAIN")
        & sgnn["SGNN_RAW_SUPPORT"]
        & sgnn["TARGET_SIGNAL"]
        & (
            status.eq("ROBUST_MAIN")
            |
            (
                status.eq("")
                & evidence.eq("ROBUST")
            )
        )
    )

    # -----------------------------------------------------------------
    # Explicit interaction support
    # -----------------------------------------------------------------

    sgnn["SGNN_INTERACTION_SUPPORT"] = (
        sgnn["FEATURE_TYPE"].eq(
            "INTERACTION"
        )
        & sgnn["SGNN_RAW_SUPPORT"]
        & sgnn["TARGET_SIGNAL"]
        & evidence.eq("ROBUST")
        & (
            status.eq("ROBUST_INTERACTION")
            |
            status.eq("")
        )
    )

    # -----------------------------------------------------------------
    # MAIN effects:
    # normalize encoded SGNN feature to source covariate.
    # -----------------------------------------------------------------

    main = sgnn[
        sgnn["FEATURE_TYPE"].eq("MAIN")
    ].copy()

    if "SOURCE_FEATURE" in main.columns:
        main["CONSENSUS_FEATURE"] = (
            main["SOURCE_FEATURE"]
            .fillna("")
            .astype(str)
            .str.strip()
        )

        blank = (
            main["CONSENSUS_FEATURE"]
            .eq("")
        )

        main.loc[
            blank,
            "CONSENSUS_FEATURE",
        ] = main.loc[
            blank,
            "FEATURE",
        ].astype(str)

    else:
        main["CONSENSUS_FEATURE"] = (
            main["FEATURE"]
            .astype(str)
        )

    main_groups = []

    for (
        target,
        feature,
    ), g in main.groupby(
        [
            "TARGET",
            "CONSENSUS_FEATURE",
        ],
        dropna=False,
    ):
        support = bool(
            g[
                "SGNN_INDEPENDENT_MAIN_SUPPORT"
            ].any()
        )

        stability = np.nan

        if "STABILITY" in g.columns:
            numeric_stability = pd.to_numeric(
                g["STABILITY"],
                errors="coerce",
            )

            if numeric_stability.notna().any():
                stability = float(
                    numeric_stability.max()
                )

        status_detail = (
            _combine_text(
                g["V3_STATUS_DETAIL"]
            )
            if "V3_STATUS_DETAIL" in g.columns
            else ""
        )

        interaction_parent_only = bool(
            (
                g.get(
                    "IS_VALIDATED_INTERACTION_PARENT",
                    pd.Series(
                        False,
                        index=g.index,
                    ),
                )
                .fillna(False)
                .astype(bool)
            ).any()
            and not support
        )

        main_groups.append(
            {
                "TARGET":
                    target,
                "FEATURE":
                    feature,
                "FEATURE_TYPE":
                    "MAIN",
                "SOURCE_FEATURE":
                    feature,
                "PARENT_1":
                    "",
                "PARENT_2":
                    "",
                "PARENT_1_SOURCE":
                    "",
                "PARENT_2_SOURCE":
                    "",
                "SGNN_SUPPORT":
                    support,
                "SGNN_STABILITY":
                    stability,
                "SGNN_EVIDENCE_CLASS":
                    (
                        "ROBUST"
                        if support
                        else _best_evidence(
                            g[
                                "EVIDENCE_CLASS"
                            ]
                        )
                    ),
                "SGNN_STATUS_DETAIL":
                    status_detail,
                "SGNN_INTERACTION_PARENT_ONLY":
                    interaction_parent_only,
            }
        )

    main_out = pd.DataFrame(
        main_groups
    )

    # -----------------------------------------------------------------
    # INTERACTIONS:
    # keep explicit encoded interaction identity.
    # -----------------------------------------------------------------

    interaction = sgnn[
        sgnn["FEATURE_TYPE"].eq(
            "INTERACTION"
        )
    ].copy()

    interaction_rows = []

    for _, row in interaction.iterrows():
        stability = pd.to_numeric(
            pd.Series(
                [
                    row.get(
                        "STABILITY",
                        np.nan,
                    )
                ]
            ),
            errors="coerce",
        ).iloc[0]

        interaction_rows.append(
            {
                "TARGET":
                    row["TARGET"],
                "FEATURE":
                    row["FEATURE"],
                "FEATURE_TYPE":
                    "INTERACTION",
                "SOURCE_FEATURE":
                    "",
                "PARENT_1":
                    row.get(
                        "PARENT_1",
                        "",
                    ),
                "PARENT_2":
                    row.get(
                        "PARENT_2",
                        "",
                    ),
                "PARENT_1_SOURCE":
                    row.get(
                        "PARENT_1_SOURCE",
                        "",
                    ),
                "PARENT_2_SOURCE":
                    row.get(
                        "PARENT_2_SOURCE",
                        "",
                    ),
                "SGNN_SUPPORT":
                    bool(
                        row[
                            "SGNN_INTERACTION_SUPPORT"
                        ]
                    ),
                "SGNN_STABILITY":
                    stability,
                "SGNN_EVIDENCE_CLASS":
                    str(
                        row.get(
                            "EVIDENCE_CLASS",
                            "",
                        )
                    ),
                "SGNN_STATUS_DETAIL":
                    str(
                        row.get(
                            "V3_STATUS_DETAIL",
                            "",
                        )
                    ),
                "SGNN_INTERACTION_PARENT_ONLY":
                    False,
            }
        )

    interaction_out = pd.DataFrame(
        interaction_rows
    )

    frames = [
        x for x in [
            main_out,
            interaction_out,
        ]
        if not x.empty
    ]

    if not frames:
        raise ValueError(
            "SGNN V3 produced no consensus evidence."
        )

    return pd.concat(
        frames,
        ignore_index=True,
        sort=False,
    )


def run(cfg: dict):
    xgb = table_dir(
        cfg,
        "02_XGBoost",
    )

    shap_dir = table_dir(
        cfg,
        "03_SHAP",
    )

    sgnn_dir = table_dir(
        cfg,
        "04_SGNN",
    )

    out = table_dir(
        cfg,
        "05_Consensus",
    )

    # =================================================================
    # XGBoost evidence
    # =================================================================

    permutation = _read(
        xgb
        / "permutation_importance.csv"
    )

    gain = _read(
        xgb
        / "xgboost_gain_importance.csv"
    )

    perm = (
        permutation
        .groupby(
            [
                "TARGET",
                "FEATURE",
            ],
            as_index=False,
        )
        .agg(
            XGB_PERMUTATION_SCORE=(
                "IMPORTANCE_MEAN",
                "sum",
            )
        )
    )

    perm[
        "XGB_PERMUTATION_RANK"
    ] = (
        perm
        .groupby("TARGET")[
            "XGB_PERMUTATION_SCORE"
        ]
        .rank(
            method="dense",
            ascending=False,
        )
        .astype(int)
    )

    perm[
        "XGB_PERMUTATION_SUPPORT"
    ] = (
        perm[
            "XGB_PERMUTATION_RANK"
        ] <= 5
    )

    gain_col = (
        "GAIN_NORMALIZED"
        if "GAIN_NORMALIZED"
        in gain.columns
        else "GAIN"
    )

    gg = (
        gain
        .groupby(
            [
                "TARGET",
                "FEATURE",
            ],
            as_index=False,
        )
        .agg(
            XGB_GAIN_SCORE=(
                gain_col,
                "sum",
            )
        )
    )

    gg[
        "XGB_GAIN_RANK"
    ] = (
        gg
        .groupby("TARGET")[
            "XGB_GAIN_SCORE"
        ]
        .rank(
            method="dense",
            ascending=False,
        )
        .astype(int)
    )

    gg[
        "XGB_GAIN_SUPPORT"
    ] = (
        (
            gg[
                "XGB_GAIN_RANK"
            ] <= 5
        )
        &
        (
            gg[
                "XGB_GAIN_SCORE"
            ] > 0
        )
    )

    # =================================================================
    # SHAP held-out stability evidence
    # =================================================================

    shap = _read(
        shap_dir
        / "shap_cv_stability_summary.csv"
    )

    sh = shap[
        [
            "TARGET",
            "FEATURE",
            "CV_SHAP_RANK",
            "TOP5_FREQUENCY",
            "IMPORTANCE_CV",
            "EVIDENCE_CLASS",
            "ELIGIBLE_FOR_CONSENSUS",
        ]
    ].copy()

    sh = sh.rename(
        columns={
            "CV_SHAP_RANK":
                "SHAP_RANK",
            "TOP5_FREQUENCY":
                "SHAP_TOP5_FREQUENCY",
            "IMPORTANCE_CV":
                "SHAP_IMPORTANCE_CV",
            "EVIDENCE_CLASS":
                "SHAP_EVIDENCE_CLASS",
            "ELIGIBLE_FOR_CONSENSUS":
                "SHAP_ELIGIBLE",
        }
    )

    sh["SHAP_SUPPORT"] = _as_bool(
        sh["SHAP_ELIGIBLE"]
    )

    # =================================================================
    # SGNN V3 evidence
    # =================================================================

    sg = _prepare_sgnn_v3(
        sgnn_dir
    )

    # =================================================================
    # Merge channels
    # =================================================================

    consensus = (
        perm
        .merge(
            gg,
            on=[
                "TARGET",
                "FEATURE",
            ],
            how="outer",
        )
        .merge(
            sh,
            on=[
                "TARGET",
                "FEATURE",
            ],
            how="outer",
        )
        .merge(
            sg,
            on=[
                "TARGET",
                "FEATURE",
            ],
            how="outer",
        )
    )

    for col in [
        "XGB_PERMUTATION_SUPPORT",
        "XGB_GAIN_SUPPORT",
        "SHAP_SUPPORT",
        "SGNN_SUPPORT",
    ]:
        consensus[col] = (
            consensus[col]
            .fillna(False)
            .astype(bool)
        )

    consensus["FEATURE_TYPE"] = (
        consensus[
            "FEATURE_TYPE"
        ]
        .fillna("MAIN")
        .astype(str)
        .str.upper()
    )

    for col in [
        "SOURCE_FEATURE",
        "PARENT_1",
        "PARENT_2",
        "PARENT_1_SOURCE",
        "PARENT_2_SOURCE",
        "SGNN_STATUS_DETAIL",
    ]:
        if col not in consensus.columns:
            consensus[col] = ""

        consensus[col] = (
            consensus[col]
            .fillna("")
        )

    # =================================================================
    # Weighted consensus
    # =================================================================

    weights = (
        cfg
        .get(
            "consensus",
            {},
        )
        .get(
            "weights",
            {},
        )
    )

    channel_cols = [
        "XGB_PERMUTATION_SUPPORT",
        "XGB_GAIN_SUPPORT",
        "SHAP_SUPPORT",
        "SGNN_SUPPORT",
    ]

    consensus[
        "N_SUPPORTING_CHANNELS"
    ] = (
        consensus[
            channel_cols
        ]
        .astype(int)
        .sum(axis=1)
    )

    # Compatibility alias
    consensus[
        "N_SUPPORTING_METHODS"
    ] = consensus[
        "N_SUPPORTING_CHANNELS"
    ]

    consensus[
        "CONSENSUS_SCORE"
    ] = (
        consensus[
            "XGB_PERMUTATION_SUPPORT"
        ].astype(int)
        * float(
            weights.get(
                "xgb_permutation_top5",
                1.0,
            )
        )
        +
        consensus[
            "XGB_GAIN_SUPPORT"
        ].astype(int)
        * float(
            weights.get(
                "xgb_gain_top5",
                1.0,
            )
        )
        +
        consensus[
            "SHAP_SUPPORT"
        ].astype(int)
        * float(
            weights.get(
                "shap_stable",
                1.5,
            )
        )
        +
        consensus[
            "SGNN_SUPPORT"
        ].astype(int)
        * float(
            weights.get(
                "sgnn_robust",
                1.5,
            )
        )
    )

    strong = float(
        cfg
        .get(
            "consensus",
            {},
        )
        .get(
            "strong_score_min",
            4.0,
        )
    )

    moderate = float(
        cfg
        .get(
            "consensus",
            {},
        )
        .get(
            "moderate_score_min",
            2.5,
        )
    )

    stable_ml = (
        consensus[
            "SHAP_SUPPORT"
        ]
        |
        consensus[
            "SGNN_SUPPORT"
        ]
    )

    consensus[
        "CONSENSUS_STRENGTH"
    ] = np.select(
        [
            (
                consensus[
                    "CONSENSUS_SCORE"
                ] >= strong
            )
            &
            (
                consensus[
                    "N_SUPPORTING_CHANNELS"
                ] >= 3
            )
            &
            stable_ml,

            (
                consensus[
                    "CONSENSUS_SCORE"
                ] >= moderate
            )
            &
            (
                consensus[
                    "N_SUPPORTING_CHANNELS"
                ] >= 2
            )
            &
            stable_ml,
        ],
        [
            "Strong",
            "Moderate",
        ],
        default=np.where(
            consensus[
                "N_SUPPORTING_CHANNELS"
            ] > 0,
            "Weak",
            "Unsupported",
        ),
    )

    # =================================================================
    # AI06 eligibility
    # =================================================================

    min_methods_main = int(
        cfg
        .get(
            "consensus",
            {},
        )
        .get(
            "min_methods_main",
            2,
        )
    )

    main_rule = (
        consensus[
            "FEATURE_TYPE"
        ].eq("MAIN")
        &
        consensus[
            "CONSENSUS_STRENGTH"
        ].isin(
            [
                "Strong",
                "Moderate",
            ]
        )
        &
        stable_ml
        &
        (
            consensus[
                "N_SUPPORTING_CHANNELS"
            ] >= min_methods_main
        )
    )

    # Explicit robust SGNN interaction.
    # Do NOT convert parents into main-effect votes.
    robust_interaction = (
        consensus[
            "FEATURE_TYPE"
        ].eq("INTERACTION")
        &
        consensus[
            "SGNN_SUPPORT"
        ]
        &
        consensus[
            "SGNN_EVIDENCE_CLASS"
        ]
        .fillna("")
        .astype(str)
        .str.upper()
        .eq("ROBUST")
    )

    consensus[
        "STAGE_06_ELIGIBLE"
    ] = (
        main_rule
        |
        robust_interaction
    )

    # Only Strong MAIN effects are automatic.
    # Moderate MAIN effects require scientific review.
    consensus[
        "AUTO_TEST"
    ] = (
        main_rule
        &
        consensus[
            "CONSENSUS_STRENGTH"
        ].eq("Strong")
    )

    consensus[
        "STAGE_06_ACTION"
    ] = np.select(
        [
            (
                main_rule
                &
                consensus[
                    "CONSENSUS_STRENGTH"
                ].eq("Strong")
            ),
            (
                main_rule
                &
                consensus[
                    "CONSENSUS_STRENGTH"
                ].eq("Moderate")
            ),
            robust_interaction,
        ],
        [
            "Prioritize for automated candidate testing",
            "Scientific review before testing",
            "Scientific review before interaction testing",
        ],
        default=(
            "Do not automate into PopPK testing"
        ),
    )

    # =================================================================
    # Smoke/full provenance
    # =================================================================

    upstream_modes = {
        "xgboost":
            str(
                cfg.get(
                    "xgboost",
                    {},
                ).get(
                    "run_mode",
                    "full",
                )
            ).lower(),
        "shap":
            str(
                cfg.get(
                    "shap",
                    {},
                ).get(
                    "run_mode",
                    "full",
                )
            ).lower(),
        "sgnn":
            str(
                cfg.get(
                    "sgnn",
                    {},
                ).get(
                    "run_mode",
                    "full",
                )
            ).lower(),
    }

    is_smoke = any(
        mode == "smoke"
        for mode
        in upstream_modes.values()
    )

    scientific_status = (
        "SOFTWARE_SMOKE_TEST"
        if is_smoke
        else "FULL_ANALYSIS"
    )

    consensus[
        "SCIENTIFIC_STATUS"
    ] = scientific_status

    # =================================================================
    # Ranking
    # =================================================================

    consensus[
        "STRENGTH_ORDER"
    ] = (
        consensus[
            "CONSENSUS_STRENGTH"
        ]
        .map(
            {
                "Strong": 1,
                "Moderate": 2,
                "Weak": 3,
                "Unsupported": 4,
            }
        )
        .fillna(5)
    )

    consensus = (
        consensus
        .sort_values(
            [
                "TARGET",
                "STRENGTH_ORDER",
                "CONSENSUS_SCORE",
            ],
            ascending=[
                True,
                True,
                False,
            ],
        )
        .reset_index(
            drop=True
        )
    )

    consensus[
        "CONSENSUS_RANK"
    ] = (
        consensus
        .groupby("TARGET")
        .cumcount()
        + 1
    )

    # =================================================================
    # Outputs
    # =================================================================

    consensus.to_csv(
        out
        / "revised_consensus_covariate_ranking.csv",
        index=False,
    )

    stage6_cols = [
        c for c in [
            "TARGET",
            "FEATURE",
            "SOURCE_FEATURE",
            "FEATURE_TYPE",
            "PARENT_1",
            "PARENT_2",
            "PARENT_1_SOURCE",
            "PARENT_2_SOURCE",
            "CONSENSUS_RANK",
            "CONSENSUS_SCORE",
            "CONSENSUS_STRENGTH",
            "N_SUPPORTING_CHANNELS",
            "N_SUPPORTING_METHODS",
            "XGB_PERMUTATION_SUPPORT",
            "XGB_GAIN_SUPPORT",
            "SHAP_SUPPORT",
            "SGNN_SUPPORT",
            "SHAP_EVIDENCE_CLASS",
            "SGNN_EVIDENCE_CLASS",
            "SGNN_STATUS_DETAIL",
            "SGNN_INTERACTION_PARENT_ONLY",
            "AUTO_TEST",
            "STAGE_06_ACTION",
            "SCIENTIFIC_STATUS",
        ]
        if c in consensus.columns
    ]

    consensus.loc[
        consensus[
            "STAGE_06_ELIGIBLE"
        ],
        stage6_cols,
    ].to_csv(
        out
        / "stage_06_candidate_covariates.csv",
        index=False,
    )

    consensus.loc[
        ~consensus[
            "STAGE_06_ELIGIBLE"
        ]
    ].to_csv(
        out
        / "rejected_or_unstable_covariates.csv",
        index=False,
    )

    save_json(
        {
            "scientific_status":
                scientific_status,
            "upstream_run_modes":
                upstream_modes,
            "weights": {
                "xgb_permutation_top5":
                    float(
                        weights.get(
                            "xgb_permutation_top5",
                            1.0,
                        )
                    ),
                "xgb_gain_top5":
                    float(
                        weights.get(
                            "xgb_gain_top5",
                            1.0,
                        )
                    ),
                "shap_stable":
                    float(
                        weights.get(
                            "shap_stable",
                            1.5,
                        )
                    ),
                "sgnn_robust":
                    float(
                        weights.get(
                            "sgnn_robust",
                            1.5,
                        )
                    ),
            },
            "strong_score_min":
                strong,
            "moderate_score_min":
                moderate,
            "min_channels_main":
                min_methods_main,
            "interaction_rule":
                (
                    "Explicit ROBUST SGNN interaction "
                    "eligible for scientific review; "
                    "interaction parents do not create "
                    "independent SGNN main support."
                ),
        },
        out.parent
        / "consensus_run_manifest.json",
    )

    print("=" * 80)
    print("Consensus complete")
    print(
        f"Scientific status: "
        f"{scientific_status}"
    )
    print(
        f"Output: {out}"
    )

    if is_smoke:
        print(
            "NOTE: consensus candidates are "
            "software-validation results only."
        )

    print("=" * 80)
