from __future__ import annotations

from collections import defaultdict

import numpy as np
import pandas as pd
from sklearn.inspection import permutation_importance
from sklearn.metrics import mean_absolute_error, mean_squared_error, r2_score
from sklearn.model_selection import RepeatedKFold
from xgboost import XGBRegressor

from common import encode_features, feature_lists, load_subject_data, save_json, table_dir


def _params(seed: int):
    return dict(
        objective="reg:squarederror",
        n_estimators=300,
        learning_rate=0.03,
        max_depth=2,
        min_child_weight=3,
        subsample=0.80,
        colsample_bytree=0.80,
        reg_alpha=0.10,
        reg_lambda=1.00,
        random_state=seed,
        n_jobs=-1,
        verbosity=0,
    )


def run(cfg: dict):
    df = load_subject_data(cfg)
    continuous, categorical, predictors = feature_lists(cfg)
    X, feature_map = encode_features(df, continuous, categorical)
    seed = int(cfg.get("xgboost", {}).get("random_seed", 20260704))
    n_splits = int(cfg.get("xgboost", {}).get("n_splits", 5))
    n_repeats = int(cfg.get("xgboost", {}).get("n_repeats", 10))
    cv = RepeatedKFold(n_splits=n_splits, n_repeats=n_repeats, random_state=seed)

    fold_rows, oof_rows, gain_rows, perm_rows = [], [], [], []
    ids = df[cfg["input"]["id_column"]].to_numpy()

    for target in cfg["ai"]["targets"]:
        y = df[target].astype(float).to_numpy()
        pred_sum = np.zeros(len(df), dtype=float)
        pred_count = np.zeros(len(df), dtype=int)
        fold_index = 0
        for train_idx, test_idx in cv.split(X):
            fold_index += 1
            model = XGBRegressor(**_params(seed + fold_index))
            model.fit(X.iloc[train_idx], y[train_idx])
            pred = model.predict(X.iloc[test_idx])
            pred_sum[test_idx] += pred
            pred_count[test_idx] += 1
            fold_rows.append({
                "TARGET": target,
                "RUN": fold_index,
                "RMSE": float(np.sqrt(mean_squared_error(y[test_idx], pred))),
                "MAE": float(mean_absolute_error(y[test_idx], pred)),
                "R2": float(r2_score(y[test_idx], pred)),
            })

        oof = pred_sum / np.maximum(pred_count, 1)
        for sid, obs, pred in zip(ids, y, oof):
            oof_rows.append({"TARGET": target, "ID": sid, "OBSERVED": obs, "PREDICTED_MEAN": pred, "RESIDUAL": obs - pred})

        final_model = XGBRegressor(**_params(seed))
        final_model.fit(X, y)
        booster_gain = final_model.get_booster().get_score(importance_type="gain")
        encoded_gain = pd.DataFrame({
            "ENCODED_FEATURE": list(X.columns),
            "GAIN": [booster_gain.get(f"f{i}", 0.0) for i in range(X.shape[1])],
        })
        encoded_gain["FEATURE"] = encoded_gain["ENCODED_FEATURE"].map(feature_map)
        agg_gain = encoded_gain.groupby("FEATURE", as_index=False)["GAIN"].sum()
        total_gain = agg_gain["GAIN"].sum()
        agg_gain["GAIN_NORMALIZED"] = agg_gain["GAIN"] / total_gain if total_gain > 0 else 0.0
        agg_gain["TARGET"] = target
        gain_rows.extend(agg_gain[["TARGET", "FEATURE", "GAIN", "GAIN_NORMALIZED"]].to_dict("records"))

        # Kept compatible with the current notebook: final-model permutation importance.
        perm = permutation_importance(
            final_model, X, y,
            scoring="neg_root_mean_squared_error",
            n_repeats=50, random_state=seed, n_jobs=-1,
        )
        enc_perm = pd.DataFrame({
            "ENCODED_FEATURE": list(X.columns),
            "IMPORTANCE_MEAN": perm.importances_mean,
            "IMPORTANCE_SD": perm.importances_std,
        })
        enc_perm["FEATURE"] = enc_perm["ENCODED_FEATURE"].map(feature_map)
        agg_perm = enc_perm.groupby("FEATURE", as_index=False).agg(
            IMPORTANCE_MEAN=("IMPORTANCE_MEAN", "sum"),
            IMPORTANCE_SD=("IMPORTANCE_SD", lambda s: float(np.sqrt(np.square(s).sum()))),
        )
        agg_perm["TARGET"] = target
        perm_rows.extend(agg_perm[["TARGET", "FEATURE", "IMPORTANCE_MEAN", "IMPORTANCE_SD"]].to_dict("records"))

    out = table_dir(cfg, "02_XGBoost")
    pd.DataFrame(fold_rows).to_csv(out / "metrics_by_fold.csv", index=False)
    oof_df = pd.DataFrame(oof_rows)
    oof_df.to_csv(out / "out_of_fold_predictions.csv", index=False)
    overall = oof_df.groupby("TARGET").apply(
        lambda g: pd.Series({
            "RMSE": np.sqrt(mean_squared_error(g.OBSERVED, g.PREDICTED_MEAN)),
            "MAE": mean_absolute_error(g.OBSERVED, g.PREDICTED_MEAN),
            "R2": r2_score(g.OBSERVED, g.PREDICTED_MEAN),
        }), include_groups=False
    ).reset_index()
    overall.to_csv(out / "overall_oof_metrics.csv", index=False)
    pd.DataFrame(gain_rows).sort_values(["TARGET", "GAIN_NORMALIZED"], ascending=[True, False]).to_csv(out / "xgboost_gain_importance.csv", index=False)
    pd.DataFrame(perm_rows).sort_values(["TARGET", "IMPORTANCE_MEAN"], ascending=[True, False]).to_csv(out / "permutation_importance.csv", index=False)
    save_json({"targets": cfg["ai"]["targets"], "predictors": predictors, "categorical": categorical, "parameters": _params(seed)}, out.parent / "xgboost_configuration.json")
    print(f"XGBoost complete: {out}")
