from __future__ import annotations

import numpy as np
import pandas as pd
import shap
from sklearn.metrics import mean_absolute_error, mean_squared_error, r2_score
from sklearn.model_selection import RepeatedKFold
from xgboost import XGBRegressor

from common import encode_features, feature_lists, load_subject_data, save_json, table_dir
from xgboost_engine import _params


def run(cfg: dict):
    df = load_subject_data(cfg)
    continuous, categorical, predictors = feature_lists(cfg)
    X, feature_map = encode_features(df, continuous, categorical)
    seed = int(cfg.get("shap", {}).get("random_seed", 20260704))
    n_splits = int(cfg.get("shap", {}).get("n_splits", 5))
    n_repeats = int(cfg.get("shap", {}).get("n_repeats", 10))
    cv = RepeatedKFold(n_splits=n_splits, n_repeats=n_repeats, random_state=seed)

    fold_importance_rows = []
    subject_rows = []
    prediction_rows = []
    ids = df[cfg["input"]["id_column"]].to_numpy()

    for target in cfg["ai"]["targets"]:
        y = df[target].astype(float).to_numpy()
        split_index = 0
        for train_idx, test_idx in cv.split(X):
            split_index += 1
            model = XGBRegressor(**_params(seed + split_index))
            model.fit(X.iloc[train_idx], y[train_idx])
            pred = model.predict(X.iloc[test_idx])
            explainer = shap.TreeExplainer(model)
            sv = np.asarray(explainer.shap_values(X.iloc[test_idx]))
            abs_mean = np.abs(sv).mean(axis=0)

            enc_imp = pd.DataFrame({"ENCODED_FEATURE": X.columns, "ABS_SHAP": abs_mean})
            enc_imp["FEATURE"] = enc_imp["ENCODED_FEATURE"].map(feature_map)
            agg_imp = enc_imp.groupby("FEATURE", as_index=False)["ABS_SHAP"].sum().sort_values("ABS_SHAP", ascending=False)
            total = agg_imp["ABS_SHAP"].sum()
            agg_imp["NORMALIZED_IMPORTANCE"] = agg_imp["ABS_SHAP"] / total if total > 0 else 0.0
            agg_imp["RANK"] = np.arange(1, len(agg_imp) + 1)
            agg_imp["TARGET"] = target
            agg_imp["RUN"] = split_index
            fold_importance_rows.extend(agg_imp.to_dict("records"))

            # Aggregate encoded SHAP back to original variables for each held-out subject.
            for local_i, row_i in enumerate(test_idx):
                feature_values = {}
                feature_shap = {}
                for encoded_j, encoded_name in enumerate(X.columns):
                    original = feature_map[encoded_name]
                    feature_shap[original] = feature_shap.get(original, 0.0) + float(sv[local_i, encoded_j])
                for feature in predictors:
                    feature_values[feature] = df.iloc[row_i][feature]
                for feature in predictors:
                    subject_rows.append({
                        "TARGET": target,
                        "RUN": split_index,
                        "ID": ids[row_i],
                        "FEATURE": feature,
                        "FEATURE_VALUE": feature_values[feature],
                        "SHAP_VALUE": feature_shap.get(feature, 0.0),
                    })
                prediction_rows.append({"TARGET": target, "RUN": split_index, "ID": ids[row_i], "OBSERVED": y[row_i], "PREDICTED": pred[local_i]})

    fold_imp = pd.DataFrame(fold_importance_rows)
    stability = fold_imp.groupby(["TARGET", "FEATURE"], as_index=False).agg(
        MEAN_ABS_SHAP=("ABS_SHAP", "mean"),
        MEAN_NORMALIZED_IMPORTANCE=("NORMALIZED_IMPORTANCE", "mean"),
        MEDIAN_RANK=("RANK", "median"),
        SD_RANK=("RANK", "std"),
        TOP3_FREQUENCY=("RANK", lambda x: float(np.mean(x <= 3))),
        TOP5_FREQUENCY=("RANK", lambda x: float(np.mean(x <= 5))),
        TOP10_FREQUENCY=("RANK", lambda x: float(np.mean(x <= 10))),
        SD_NORMALIZED_IMPORTANCE=("NORMALIZED_IMPORTANCE", "std"),
    )
    stability["IMPORTANCE_CV"] = stability["SD_NORMALIZED_IMPORTANCE"] / stability["MEAN_NORMALIZED_IMPORTANCE"].replace(0, np.nan)
    stability["CV_SHAP_RANK"] = stability.groupby("TARGET")["MEAN_ABS_SHAP"].rank(method="dense", ascending=False).astype(int)
    stability["ELIGIBLE_FOR_CONSENSUS"] = (
        (stability.TOP5_FREQUENCY >= 0.50)
        & (stability.MEDIAN_RANK <= 5)
        & (stability.MEAN_NORMALIZED_IMPORTANCE >= 0.05)
        & (stability.IMPORTANCE_CV.fillna(np.inf) <= 1.00)
    )
    stability["EVIDENCE_CLASS"] = np.where(stability.ELIGIBLE_FOR_CONSENSUS, "STABLE", "UNSTABLE")

    subject_df = pd.DataFrame(subject_rows)
    subject_avg = subject_df.groupby(["TARGET", "ID", "FEATURE"], as_index=False).agg(
        FEATURE_VALUE=("FEATURE_VALUE", "first"), SHAP_VALUE=("SHAP_VALUE", "mean")
    )
    relationship_rows = []
    for (target, feature), g in subject_avg.groupby(["TARGET", "FEATURE"]):
        numeric_x = pd.to_numeric(g.FEATURE_VALUE, errors="coerce")
        if numeric_x.notna().sum() >= 5 and numeric_x.nunique() > 2:
            corr = numeric_x.corr(g.SHAP_VALUE, method="spearman")
            suggestion = "approximately monotonic" if pd.notna(corr) and abs(corr) >= 0.5 else "weak_or_complex"
        else:
            corr = np.nan
            suggestion = "categorical_or_discrete"
        relationship_rows.append({"TARGET": target, "FEATURE": feature, "SPEARMAN_FEATURE_SHAP": corr, "RELATIONSHIP_SUGGESTION": suggestion})

    out = table_dir(cfg, "03_SHAP")
    stability.sort_values(["TARGET", "CV_SHAP_RANK"]).to_csv(out / "shap_cv_stability_summary.csv", index=False)
    stability[stability.ELIGIBLE_FOR_CONSENSUS].to_csv(out / "shap_eligible_covariates_for_consensus.csv", index=False)
    subject_avg.to_csv(out / "shap_oof_subject_values.csv", index=False)
    pd.DataFrame(relationship_rows).to_csv(out / "shap_oof_relationship_suggestions.csv", index=False)
    pd.DataFrame(prediction_rows).to_csv(out / "shap_cv_predictions.csv", index=False)
    save_json({
        "random_seed": seed, "n_splits": n_splits, "n_repeats": n_repeats,
        "targets": cfg["ai"]["targets"], "predictors": predictors,
        "eligibility_rules": {"top5_frequency_min": 0.50, "median_rank_max": 5, "mean_normalized_importance_min": 0.05, "importance_cv_max": 1.0}
    }, out.parent / "shap_cv_configuration.json")
    print(f"SHAP complete: {out}")
