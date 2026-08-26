#!/usr/bin/env python3

import argparse
import hashlib
import json
from pathlib import Path

import matplotlib
matplotlib.use("Agg")

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd

from sklearn.metrics import (
    mean_absolute_error,
    mean_squared_error,
    r2_score,
)
from sklearn.model_selection import train_test_split

from xgboost import XGBRegressor


PREDICTOR_COLUMNS = [
    "AGE",
    "WT",
    "CRCL",
    "ALB",
    "ALT",
    "AST",
    "HGB",
    "TARGET_LESION_SUM",
    "SEX",
    "ECOG",
    "PRIOR_IO",
    "PRIOR_DOCETAXEL",
    "SMOKING_HISTORY",
    "LIVER_METS",
]

TARGET_COLUMNS = [
    "ETA_CL",
    "ETA_VC",
]

RANDOM_STATE = 42
TEST_SIZE = 0.25


def md5_file(path):
    h = hashlib.md5()

    with open(path, "rb") as handle:
        for block in iter(lambda: handle.read(1024 * 1024), b""):
            h.update(block)

    return h.hexdigest()


def build_feature_map(source, encoded_columns):
    rows = []

    categorical_columns = [
        column
        for column in PREDICTOR_COLUMNS
        if not pd.api.types.is_numeric_dtype(source[column])
    ]

    for feature in encoded_columns:
        source_covariate = feature
        encoded_level = ""

        for column in categorical_columns:
            prefix = column + "_"

            if feature.startswith(prefix):
                source_covariate = column
                encoded_level = feature[len(prefix):]
                break

        rows.append(
            {
                "encoded_feature": feature,
                "source_covariate": source_covariate,
                "encoded_level": encoded_level,
            }
        )

    return pd.DataFrame(rows)


def fit_target(X, y, target, train_index, test_index):
    X_train = X.loc[train_index]
    X_test = X.loc[test_index]

    y_train = y.loc[train_index]
    y_test = y.loc[test_index]

    model = XGBRegressor(
        n_estimators=200,
        max_depth=3,
        learning_rate=0.05,
        subsample=0.8,
        colsample_bytree=0.8,
        objective="reg:squarederror",
        random_state=RANDOM_STATE,
    )

    model.fit(
        X_train,
        y_train,
    )

    prediction = model.predict(X_test)

    rmse = np.sqrt(
        mean_squared_error(
            y_test,
            prediction,
        )
    )

    mae = mean_absolute_error(
        y_test,
        prediction,
    )

    r2 = r2_score(
        y_test,
        prediction,
    )

    metrics = pd.DataFrame(
        [
            {
                "target": target,
                "n_total": len(X),
                "n_train": len(X_train),
                "n_test": len(X_test),
                "test_fraction": TEST_SIZE,
                "random_state": RANDOM_STATE,
                "RMSE": rmse,
                "MAE": mae,
                "R2": r2,
            }
        ]
    )

    importance = pd.DataFrame(
        {
            "target": target,
            "feature": X.columns,
            "importance": model.feature_importances_,
        }
    )

    importance = importance.sort_values(
        "importance",
        ascending=False,
    ).reset_index(drop=True)

    importance["rank"] = np.arange(
        1,
        len(importance) + 1,
    )

    predictions = pd.DataFrame(
        {
            "row_index": test_index,
            "actual": y_test.to_numpy(),
            "predicted": prediction,
        }
    )

    return model, metrics, importance, predictions


def save_importance_plot(
    importance,
    target,
    output_path,
    top_n=10,
):
    plot_df = (
        importance
        .sort_values(
            "importance",
            ascending=False,
        )
        .head(top_n)
        .sort_values(
            "importance",
            ascending=True,
        )
    )

    plt.figure(
        figsize=(8, 6)
    )

    plt.barh(
        plot_df["feature"],
        plot_df["importance"],
    )

    plt.xlabel(
        "XGBoost feature importance"
    )

    plt.ylabel(
        "Covariate"
    )

    plt.title(
        f"Top {top_n} Covariates for {target}"
    )

    plt.tight_layout()

    plt.savefig(
        output_path,
        dpi=150,
    )

    plt.close()


def main():
    parser = argparse.ArgumentParser()

    parser.add_argument(
        "--input",
        required=True,
    )

    parser.add_argument(
        "--output",
        required=True,
    )

    args = parser.parse_args()

    input_path = Path(
        args.input
    ).resolve()

    output_dir = Path(
        args.output
    ).resolve()

    data_dir = output_dir / "Data"
    tables_dir = output_dir / "Tables"
    models_dir = output_dir / "Models"
    figures_dir = output_dir / "Figures"

    for directory in [
        data_dir,
        tables_dir,
        models_dir,
        figures_dir,
    ]:
        directory.mkdir(
            parents=True,
            exist_ok=True,
        )

    df = pd.read_csv(
        input_path
    )

    required = (
        ["ID"]
        + TARGET_COLUMNS
        + PREDICTOR_COLUMNS
    )

    missing = [
        column
        for column in required
        if column not in df.columns
    ]

    if missing:
        raise RuntimeError(
            "AI02 input is missing required column(s): "
            + ", ".join(missing)
        )

    if df["ID"].duplicated().any():
        raise RuntimeError(
            "AI02 requires one row per subject."
        )

    for target in TARGET_COLUMNS:
        values = pd.to_numeric(
            df[target],
            errors="coerce",
        )

        if not np.isfinite(values).all():
            raise RuntimeError(
                f"AI02 target {target} contains non-finite values."
            )

        df[target] = values

    X_source = df[
        PREDICTOR_COLUMNS
    ].copy()

    if X_source.isna().any().any():
        raise RuntimeError(
            "AI02 candidate covariates contain missing values."
        )

    X_encoded = pd.get_dummies(
        X_source,
        drop_first=True,
    )

    for column in X_encoded.columns:
        if X_encoded[column].dtype == bool:
            X_encoded[column] = (
                X_encoded[column]
                .astype(int)
            )

    X_encoded = X_encoded.apply(
        pd.to_numeric,
        errors="raise",
    )

    if not np.isfinite(
        X_encoded.to_numpy(
            dtype=float
        )
    ).all():
        raise RuntimeError(
            "AI02 encoded feature matrix contains non-finite values."
        )

    feature_map = build_feature_map(
        X_source,
        X_encoded.columns,
    )

    feature_matrix = pd.concat(
        [
            df[["ID"]].reset_index(drop=True),
            X_encoded.reset_index(drop=True),
        ],
        axis=1,
    )

    feature_matrix.to_csv(
        data_dir / "ai02_encoded_feature_matrix.csv",
        index=False,
    )

    feature_map.to_csv(
        tables_dir / "ai02_feature_encoding_map.csv",
        index=False,
    )

    # --------------------------------------------------------
    # One deterministic split shared by ETA_CL and ETA_VC.
    # This is equivalent to calling train_test_split with the
    # same X and random_state=42 separately for each target.
    # --------------------------------------------------------

    all_index = np.arange(
        len(df)
    )

    train_index, test_index = train_test_split(
        all_index,
        test_size=TEST_SIZE,
        random_state=RANDOM_STATE,
    )

    split_table = pd.DataFrame(
        {
            "row_index": all_index,
            "ID": df["ID"],
            "split": np.where(
                np.isin(
                    all_index,
                    test_index,
                ),
                "TEST",
                "TRAIN",
            ),
        }
    )

    split_table.to_csv(
        tables_dir / "ai02_train_test_split.csv",
        index=False,
    )

    all_metrics = []
    all_importance = []
    all_predictions = []

    for target in TARGET_COLUMNS:
        y = df[target]

        model, metrics, importance, predictions = fit_target(
            X_encoded,
            y,
            target,
            train_index,
            test_index,
        )

        model_path = (
            models_dir
            / f"ai02_xgboost_{target}.json"
        )

        model.save_model(
            str(model_path)
        )

        predictions["target"] = target

        predictions = predictions.merge(
            df[["ID"]],
            left_on="row_index",
            right_index=True,
            how="left",
        )

        all_metrics.append(
            metrics
        )

        all_importance.append(
            importance
        )

        all_predictions.append(
            predictions
        )

        save_importance_plot(
            importance,
            target,
            figures_dir
            / f"ai02_xgboost_importance_{target}.png",
        )

    metrics_df = pd.concat(
        all_metrics,
        ignore_index=True,
    )

    importance_df = pd.concat(
        all_importance,
        ignore_index=True,
    )

    prediction_df = pd.concat(
        all_predictions,
        ignore_index=True,
    )

    metrics_df.to_csv(
        tables_dir / "ai02_model_performance.csv",
        index=False,
    )

    importance_df.to_csv(
        tables_dir / "ai02_feature_importance.csv",
        index=False,
    )

    prediction_df.to_csv(
        tables_dir / "ai02_test_predictions.csv",
        index=False,
    )

    # --------------------------------------------------------
    # Aggregate dummy-level importance back to source
    # covariates for later AI05 consensus.
    # --------------------------------------------------------

    source_importance = importance_df.merge(
        feature_map,
        left_on="feature",
        right_on="encoded_feature",
        how="left",
    )

    source_importance = (
        source_importance
        .groupby(
            [
                "target",
                "source_covariate",
            ],
            as_index=False,
        )["importance"]
        .sum()
    )

    source_importance = source_importance.sort_values(
        [
            "target",
            "importance",
        ],
        ascending=[
            True,
            False,
        ],
    )

    source_importance["rank"] = (
        source_importance
        .groupby("target")
        .cumcount()
        + 1
    )

    source_importance.to_csv(
        tables_dir
        / "ai02_source_covariate_importance.csv",
        index=False,
    )

    metadata = {
        "input_file": str(input_path),
        "input_md5": md5_file(input_path),
        "targets": TARGET_COLUMNS,
        "predictors": PREDICTOR_COLUMNS,
        "encoding": "pandas.get_dummies(drop_first=True)",
        "test_size": TEST_SIZE,
        "random_state": RANDOM_STATE,
        "xgboost": {
            "n_estimators": 200,
            "max_depth": 3,
            "learning_rate": 0.05,
            "subsample": 0.8,
            "colsample_bytree": 0.8,
            "objective": "reg:squarederror",
            "random_state": RANDOM_STATE,
        },
        "n_subjects": int(len(df)),
        "n_encoded_features": int(
            X_encoded.shape[1]
        ),
    }

    with open(
        output_dir / "ai02_run_metadata.json",
        "w",
        encoding="utf-8",
    ) as handle:
        json.dump(
            metadata,
            handle,
            indent=2,
        )

    print()
    print("===== AI02 XGBOOST COMPLETE =====")
    print(metrics_df.to_string(index=False))
    print()
    print("Encoded features:", X_encoded.shape[1])
    print("Output:", output_dir)


if __name__ == "__main__":
    main()
