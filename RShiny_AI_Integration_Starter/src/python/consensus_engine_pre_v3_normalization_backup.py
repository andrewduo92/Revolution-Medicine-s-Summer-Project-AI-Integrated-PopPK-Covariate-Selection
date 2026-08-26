from __future__ import annotations

import numpy as np
import pandas as pd

from common import table_dir


def _read(path):
    if not path.exists():
        raise FileNotFoundError(path)
    return pd.read_csv(path)


def run(cfg: dict):
    xgb = table_dir(cfg, "02_XGBoost")
    shap_dir = table_dir(cfg, "03_SHAP")
    sgnn_dir = table_dir(cfg, "04_SGNN")
    out = table_dir(cfg, "05_Consensus")

    permutation = _read(xgb / "permutation_importance.csv")
    gain = _read(xgb / "xgboost_gain_importance.csv")
    shap = _read(shap_dir / "shap_cv_stability_summary.csv")
    sgnn = _read(sgnn_dir / "sgnn_cv_stability_summary.csv")

    perm = permutation.groupby(["TARGET", "FEATURE"], as_index=False).agg(XGB_PERMUTATION_SCORE=("IMPORTANCE_MEAN", "sum"))
    perm["XGB_PERMUTATION_RANK"] = perm.groupby("TARGET")["XGB_PERMUTATION_SCORE"].rank(method="dense", ascending=False).astype(int)
    perm["XGB_PERMUTATION_SUPPORT"] = perm.XGB_PERMUTATION_RANK <= 5

    gain_col = "GAIN_NORMALIZED" if "GAIN_NORMALIZED" in gain.columns else "GAIN"
    gg = gain.groupby(["TARGET", "FEATURE"], as_index=False).agg(XGB_GAIN_SCORE=(gain_col, "sum"))
    gg["XGB_GAIN_RANK"] = gg.groupby("TARGET")["XGB_GAIN_SCORE"].rank(method="dense", ascending=False).astype(int)
    gg["XGB_GAIN_SUPPORT"] = gg.XGB_GAIN_RANK <= 5

    sh = shap[["TARGET", "FEATURE", "CV_SHAP_RANK", "TOP5_FREQUENCY", "IMPORTANCE_CV", "EVIDENCE_CLASS", "ELIGIBLE_FOR_CONSENSUS"]].copy()
    sh = sh.rename(columns={
        "CV_SHAP_RANK": "SHAP_RANK",
        "TOP5_FREQUENCY": "SHAP_TOP5_FREQUENCY",
        "IMPORTANCE_CV": "SHAP_IMPORTANCE_CV",
        "EVIDENCE_CLASS": "SHAP_EVIDENCE_CLASS",
        "ELIGIBLE_FOR_CONSENSUS": "SHAP_ELIGIBLE",
    })
    sh["SHAP_SUPPORT"] = sh.SHAP_ELIGIBLE.fillna(False).astype(bool)

    sg_cols = [c for c in [
        "TARGET", "FEATURE", "FEATURE_TYPE", "SGNN_RANK", "TOP5_FREQUENCY",
        "POPULATION_FREQUENCY", "EVIDENCE_CLASS", "ELIGIBLE_FOR_CONSENSUS",
        "TARGET_HAS_PREDICTIVE_SIGNAL", "PARENT_1", "PARENT_2", "V24_CLASS"
    ] if c in sgnn.columns]
    sg = sgnn[sg_cols].copy()
    sg = sg.rename(columns={
        "TOP5_FREQUENCY": "SGNN_TOP5_FREQUENCY",
        "EVIDENCE_CLASS": "SGNN_EVIDENCE_CLASS",
        "ELIGIBLE_FOR_CONSENSUS": "SGNN_ELIGIBLE",
    })
    if "FEATURE_TYPE" not in sg: sg["FEATURE_TYPE"] = "MAIN"
    if "PARENT_1" not in sg: sg["PARENT_1"] = ""
    if "PARENT_2" not in sg: sg["PARENT_2"] = ""
    if "V24_CLASS" not in sg: sg["V24_CLASS"] = sg["SGNN_EVIDENCE_CLASS"]
    sg["SGNN_SUPPORT"] = sg.SGNN_ELIGIBLE.fillna(False).astype(bool)
    if "TARGET_HAS_PREDICTIVE_SIGNAL" in sg:
        sg["SGNN_SUPPORT"] &= sg.TARGET_HAS_PREDICTIVE_SIGNAL.fillna(False).astype(bool)

    consensus = perm.merge(gg, on=["TARGET", "FEATURE"], how="outer").merge(sh, on=["TARGET", "FEATURE"], how="outer").merge(sg, on=["TARGET", "FEATURE"], how="outer")
    for col in ["XGB_PERMUTATION_SUPPORT", "XGB_GAIN_SUPPORT", "SHAP_SUPPORT", "SGNN_SUPPORT"]:
        consensus[col] = consensus[col].fillna(False).astype(bool)
    consensus["FEATURE_TYPE"] = consensus.get("FEATURE_TYPE", "MAIN").fillna("MAIN").str.upper()
    consensus["PARENT_1"] = consensus.get("PARENT_1", "").fillna("")
    consensus["PARENT_2"] = consensus.get("PARENT_2", "").fillna("")

    weights = cfg.get("consensus", {}).get("weights", {})
    consensus["N_SUPPORTING_METHODS"] = consensus[["XGB_PERMUTATION_SUPPORT", "XGB_GAIN_SUPPORT", "SHAP_SUPPORT", "SGNN_SUPPORT"]].astype(int).sum(axis=1)
    consensus["CONSENSUS_SCORE"] = (
        consensus.XGB_PERMUTATION_SUPPORT.astype(int) * float(weights.get("xgb_permutation_top5", 1.0))
        + consensus.XGB_GAIN_SUPPORT.astype(int) * float(weights.get("xgb_gain_top5", 1.0))
        + consensus.SHAP_SUPPORT.astype(int) * float(weights.get("shap_stable", 1.5))
        + consensus.SGNN_SUPPORT.astype(int) * float(weights.get("sgnn_robust", 1.5))
    )
    strong = float(cfg.get("consensus", {}).get("strong_score_min", 4.0))
    moderate = float(cfg.get("consensus", {}).get("moderate_score_min", 2.5))
    stable_ml = consensus.SHAP_SUPPORT | consensus.SGNN_SUPPORT
    consensus["CONSENSUS_STRENGTH"] = np.select(
        [
            (consensus.CONSENSUS_SCORE >= strong) & (consensus.N_SUPPORTING_METHODS >= 3) & stable_ml,
            (consensus.CONSENSUS_SCORE >= moderate) & (consensus.N_SUPPORTING_METHODS >= 2) & stable_ml,
        ],
        ["Strong", "Moderate"],
        default=np.where(consensus.N_SUPPORTING_METHODS > 0, "Weak", "Unsupported")
    )

    main_rule = (
        consensus.FEATURE_TYPE.eq("MAIN")
        & consensus.CONSENSUS_STRENGTH.isin(["Strong", "Moderate"])
        & stable_ml
        & (consensus.N_SUPPORTING_METHODS >= int(cfg.get("consensus", {}).get("min_methods_main", 2)))
    )
    robust_interaction = (
        consensus.FEATURE_TYPE.eq("INTERACTION")
        & consensus.SGNN_SUPPORT
        & consensus.get("V24_CLASS", pd.Series(index=consensus.index, dtype=object)).fillna("").str.upper().eq("ROBUST")
    )
    consensus["STAGE_06_ELIGIBLE"] = main_rule | robust_interaction
    consensus["AUTO_TEST"] = main_rule
    consensus["STAGE_06_ACTION"] = np.select(
        [main_rule & consensus.CONSENSUS_STRENGTH.eq("Strong"), main_rule, robust_interaction],
        ["Prioritize for automated candidate testing", "Scientific review before testing", "Scientific review before interaction testing"],
        default="Do not automate into PopPK testing"
    )
    consensus["STRENGTH_ORDER"] = consensus.CONSENSUS_STRENGTH.map({"Strong": 1, "Moderate": 2, "Weak": 3, "Unsupported": 4}).fillna(5)
    consensus = consensus.sort_values(["TARGET", "STRENGTH_ORDER", "CONSENSUS_SCORE"], ascending=[True, True, False])
    consensus["CONSENSUS_RANK"] = consensus.groupby("TARGET").cumcount() + 1

    consensus.to_csv(out / "revised_consensus_covariate_ranking.csv", index=False)
    stage6_cols = [c for c in [
        "TARGET", "FEATURE", "FEATURE_TYPE", "PARENT_1", "PARENT_2", "CONSENSUS_RANK",
        "CONSENSUS_SCORE", "CONSENSUS_STRENGTH", "N_SUPPORTING_METHODS",
        "XGB_PERMUTATION_SUPPORT", "XGB_GAIN_SUPPORT", "SHAP_SUPPORT", "SGNN_SUPPORT",
        "SHAP_EVIDENCE_CLASS", "SGNN_EVIDENCE_CLASS", "V24_CLASS", "AUTO_TEST", "STAGE_06_ACTION"
    ] if c in consensus.columns]
    consensus.loc[consensus.STAGE_06_ELIGIBLE, stage6_cols].to_csv(out / "stage_06_candidate_covariates.csv", index=False)
    consensus.loc[~consensus.STAGE_06_ELIGIBLE].to_csv(out / "rejected_or_unstable_covariates.csv", index=False)
    print(f"Consensus complete: {out}")
