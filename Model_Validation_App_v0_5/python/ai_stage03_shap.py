#!/usr/bin/env python3

# ============================================================
# AI Integration - AI03 SHAP
#
# Scientific role:
#   Explain the exact saved AI02 XGBoost models.
#
# AI03 DOES NOT retrain XGBoost.
#
# Inputs:
#   AI02 encoded feature matrix
#   AI02 encoding map
#   AI02 saved ETA_CL / ETA_VC XGBoost models
#
# Outputs:
#   global SHAP importance
#   source-covariate SHAP importance
#   threshold screening
#   interaction ranking
#   relationship suggestions
#   SHAP values
#   diagnostic figures
# ============================================================

import argparse
import hashlib
import json
from pathlib import Path

import matplotlib
matplotlib.use("Agg")

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import shap

from scipy.stats import spearmanr
from sklearn.linear_model import LinearRegression
from sklearn.preprocessing import PolynomialFeatures
from sklearn.tree import DecisionTreeRegressor
from xgboost import XGBRegressor


TARGETS = [
    "ETA_CL",
    "ETA_VC",
]

CONTINUOUS_FEATURES = [
    "AGE",
    "WT",
    "CRCL",
    "ALB",
    "ALT",
    "AST",
    "HGB",
    "TARGET_LESION_SUM",
]

RANDOM_STATE = 42


def md5_file(path):

    h = hashlib.md5()

    with open(path, "rb") as handle:

        for block in iter(
            lambda: handle.read(1024 * 1024),
            b"",
        ):
            h.update(block)

    return h.hexdigest()


def load_model(path):

    model = XGBRegressor()

    model.load_model(
        str(path)
    )

    return model


def normalize_shap_values(values):

    if isinstance(values, list):

        if len(values) != 1:
            raise RuntimeError(
                "Unexpected multi-output SHAP values."
            )

        values = values[0]

    values = np.asarray(values)

    if values.ndim != 2:
        raise RuntimeError(
            "Expected a two-dimensional SHAP matrix."
        )

    return values


def normalize_interactions(values):

    if isinstance(values, list):

        if len(values) != 1:
            raise RuntimeError(
                "Unexpected multi-output SHAP interaction values."
            )

        values = values[0]

    values = np.asarray(values)

    if values.ndim != 3:
        raise RuntimeError(
            "Expected a three-dimensional SHAP interaction matrix."
        )

    return values


def save_global_plot(
    importance,
    target,
    output_path,
    top_n=12,
):

    plot_df = (
        importance
        .sort_values(
            "mean_abs_shap",
            ascending=False,
        )
        .head(top_n)
        .sort_values(
            "mean_abs_shap",
            ascending=True,
        )
    )

    plt.figure(
        figsize=(8, 6)
    )

    plt.barh(
        plot_df["feature"],
        plot_df["mean_abs_shap"],
    )

    plt.xlabel(
        "Mean absolute SHAP value"
    )

    plt.ylabel(
        "Feature"
    )

    plt.title(
        f"SHAP Global Importance: {target}"
    )

    plt.tight_layout()

    plt.savefig(
        output_path,
        dpi=150,
    )

    plt.close()


def save_summary_plot(
    shap_values,
    X,
    target,
    output_path,
):

    shap.summary_plot(
        shap_values,
        X,
        show=False,
    )

    plt.title(
        f"SHAP Summary: {target}"
    )

    plt.tight_layout()

    plt.savefig(
        output_path,
        dpi=150,
        bbox_inches="tight",
    )

    plt.close()


def save_dependence_plot(
    feature,
    shap_values,
    X,
    target,
    output_path,
):

    shap.dependence_plot(
        feature,
        shap_values,
        X,
        interaction_index=None,
        show=False,
    )

    plt.title(
        f"SHAP Dependence: {feature} -> {target}"
    )

    plt.tight_layout()

    plt.savefig(
        output_path,
        dpi=150,
        bbox_inches="tight",
    )

    plt.close()


def save_interaction_plot(
    interaction_table,
    target,
    output_path,
    top_n=10,
):

    plot_df = (
        interaction_table[
            interaction_table["target"] == target
        ]
        .head(top_n)
        .copy()
    )

    if plot_df.empty:
        return

    plot_df["interaction"] = (
        plot_df["feature_1"]
        + " x "
        + plot_df["feature_2"]
    )

    plot_df = plot_df.sort_values(
        "mean_abs_interaction_shap",
        ascending=True,
    )

    plt.figure(
        figsize=(9, 6)
    )

    plt.barh(
        plot_df["interaction"],
        plot_df["mean_abs_interaction_shap"],
    )

    plt.xlabel(
        "Mean absolute SHAP interaction"
    )

    plt.ylabel(
        "Feature interaction"
    )

    plt.title(
        f"Top SHAP Interactions: {target}"
    )

    plt.tight_layout()

    plt.savefig(
        output_path,
        dpi=150,
    )

    plt.close()


def relationship_analysis(
    X,
    shap_values,
    target,
):

    shap_df = pd.DataFrame(
        shap_values,
        columns=X.columns,
    )

    rows = []

    for feature in CONTINUOUS_FEATURES:

        if feature not in X.columns:
            continue

        temp = pd.DataFrame(
            {
                "x": X[feature],
                "shap": shap_df[feature],
            }
        ).dropna()

        if temp["x"].nunique() < 5:
            continue

        x = temp[["x"]].to_numpy()
        y = temp["shap"].to_numpy()

        linear_model = LinearRegression()
        linear_model.fit(
            x,
            y,
        )

        linear_r2 = linear_model.score(
            x,
            y,
        )

        poly = PolynomialFeatures(
            degree=2,
            include_bias=False,
        )

        x_quad = poly.fit_transform(
            x
        )

        quadratic_model = LinearRegression()
        quadratic_model.fit(
            x_quad,
            y,
        )

        quadratic_r2 = quadratic_model.score(
            x_quad,
            y,
        )

        stump = DecisionTreeRegressor(
            max_depth=1,
            random_state=RANDOM_STATE,
        )

        stump.fit(
            x,
            y,
        )

        threshold_r2 = stump.score(
            x,
            y,
        )

        if stump.tree_.feature[0] == -2:

            threshold = np.nan

        else:

            threshold = float(
                stump.tree_.threshold[0]
            )

        rho, p_value = spearmanr(
            temp["x"],
            temp["shap"],
        )

        if (
            threshold_r2 > linear_r2 + 0.10
            and threshold_r2 > 0.10
        ):

            suggestion = (
                "Threshold or piecewise effect"
            )

            possible_form = (
                f"Threshold/piecewise model for {feature}"
            )

        elif quadratic_r2 > linear_r2 + 0.10:

            suggestion = (
                "Nonlinear or curved effect"
            )

            possible_form = (
                f"Power model or log-transform for {feature}"
            )

        elif (
            abs(rho) > 0.50
            and linear_r2 > 0.10
        ):

            suggestion = (
                "Mostly monotonic relationship"
            )

            possible_form = (
                f"({feature} / reference) ^ theta"
            )

        else:

            suggestion = (
                "Weak or unclear shape"
            )

            possible_form = (
                "No clear transformation suggested"
            )

        rows.append(
            {
                "target": target,
                "feature": feature,
                "linear_R2_SHAP": linear_r2,
                "quadratic_R2_SHAP": quadratic_r2,
                "threshold_R2_SHAP": threshold_r2,
                "suggested_threshold": threshold,
                "spearman_rho": rho,
                "spearman_p_value": p_value,
                "suggested_relationship": suggestion,
                "possible_PopPK_form": possible_form,
            }
        )

    return pd.DataFrame(
        rows
    )


def threshold_analysis(
    X,
    shap_values,
    target,
):

    shap_df = pd.DataFrame(
        shap_values,
        columns=X.columns,
    )

    rows = []

    for feature in CONTINUOUS_FEATURES:

        if feature not in X.columns:
            continue

        x = X[[feature]]
        y = shap_df[feature]

        stump = DecisionTreeRegressor(
            max_depth=1,
            random_state=RANDOM_STATE,
        )

        stump.fit(
            x,
            y,
        )

        if stump.tree_.feature[0] == -2:
            continue

        rows.append(
            {
                "target": target,
                "feature": feature,
                "suggested_threshold": float(
                    stump.tree_.threshold[0]
                ),
                "threshold_R2_on_SHAP": float(
                    stump.score(
                        x,
                        y,
                    )
                ),
            }
        )

    return pd.DataFrame(
        rows
    )


def interaction_analysis(
    interaction_values,
    feature_names,
    target,
):

    interaction_abs_mean = np.abs(
        interaction_values
    ).mean(
        axis=0
    )

    rows = []

    for i in range(
        len(feature_names)
    ):

        for j in range(
            i + 1,
            len(feature_names)
        ):

            rows.append(
                {
                    "target": target,
                    "feature_1": feature_names[i],
                    "feature_2": feature_names[j],
                    "mean_abs_interaction_shap": float(
                        interaction_abs_mean[
                            i,
                            j,
                        ]
                    ),
                }
            )

    out = pd.DataFrame(
        rows
    )

    return out.sort_values(
        "mean_abs_interaction_shap",
        ascending=False,
    ).reset_index(
        drop=True
    )


def main():

    parser = argparse.ArgumentParser()

    parser.add_argument(
        "--ai02-run",
        required=True,
    )

    parser.add_argument(
        "--output",
        required=True,
    )

    args = parser.parse_args()

    ai02_run = Path(
        args.ai02_run
    ).resolve()

    output_dir = Path(
        args.output
    ).resolve()

    tables_dir = (
        output_dir
        / "Tables"
    )

    figures_dir = (
        output_dir
        / "Figures"
    )

    data_dir = (
        output_dir
        / "Data"
    )

    for directory in [
        tables_dir,
        figures_dir,
        data_dir,
    ]:

        directory.mkdir(
            parents=True,
            exist_ok=True,
        )

    matrix_path = (
        ai02_run
        / "Data"
        / "ai02_encoded_feature_matrix.csv"
    )

    map_path = (
        ai02_run
        / "Tables"
        / "ai02_feature_encoding_map.csv"
    )

    performance_path = (
        ai02_run
        / "Tables"
        / "ai02_model_performance.csv"
    )

    required_paths = [
        matrix_path,
        map_path,
        performance_path,
    ]

    for target in TARGETS:

        required_paths.append(
            ai02_run
            / "Models"
            / f"ai02_xgboost_{target}.json"
        )

    missing = [
        str(path)
        for path in required_paths
        if not path.exists()
    ]

    if missing:

        raise RuntimeError(
            "AI03 missing AI02 input(s): "
            + "; ".join(missing)
        )

    matrix = pd.read_csv(
        matrix_path
    )

    feature_map = pd.read_csv(
        map_path
    )

    if "ID" not in matrix.columns:

        raise RuntimeError(
            "AI02 encoded feature matrix does not contain ID."
        )

    ids = matrix["ID"].copy()

    X = matrix.drop(
        columns=["ID"]
    )

    X = X.apply(
        pd.to_numeric,
        errors="raise",
    )

    if not np.isfinite(
        X.to_numpy(
            dtype=float
        )
    ).all():

        raise RuntimeError(
            "AI03 feature matrix contains non-finite values."
        )

    feature_names = (
        X.columns.tolist()
    )

    all_global_importance = []
    all_thresholds = []
    all_interactions = []
    all_relationships = []
    all_source_importance = []

    for target in TARGETS:

        print(
            f"Calculating SHAP for {target}..."
        )

        model_path = (
            ai02_run
            / "Models"
            / f"ai02_xgboost_{target}.json"
        )

        model = load_model(
            model_path
        )

        explainer = shap.TreeExplainer(
            model
        )

        shap_values = normalize_shap_values(
            explainer.shap_values(
                X
            )
        )

        if shap_values.shape != X.shape:

            raise RuntimeError(
                f"SHAP dimensions do not match X for {target}."
            )

        shap_table = pd.DataFrame(
            shap_values,
            columns=feature_names,
        )

        shap_table.insert(
            0,
            "ID",
            ids.to_numpy(),
        )

        shap_table.to_csv(
            data_dir
            / f"ai03_shap_values_{target}.csv",
            index=False,
        )

        mean_abs_shap = np.abs(
            shap_values
        ).mean(
            axis=0
        )

        global_importance = pd.DataFrame(
            {
                "target": target,
                "feature": feature_names,
                "mean_abs_shap": mean_abs_shap,
            }
        )

        global_importance = (
            global_importance
            .sort_values(
                "mean_abs_shap",
                ascending=False,
            )
            .reset_index(
                drop=True
            )
        )

        global_importance["rank"] = np.arange(
            1,
            len(global_importance) + 1,
        )

        all_global_importance.append(
            global_importance
        )

        source_importance = (
            global_importance
            .merge(
                feature_map,
                left_on="feature",
                right_on="encoded_feature",
                how="left",
            )
            .groupby(
                [
                    "target",
                    "source_covariate",
                ],
                as_index=False,
            )["mean_abs_shap"]
            .sum()
        )

        source_importance = (
            source_importance
            .sort_values(
                "mean_abs_shap",
                ascending=False,
            )
            .reset_index(
                drop=True
            )
        )

        source_importance["rank"] = np.arange(
            1,
            len(source_importance) + 1,
        )

        all_source_importance.append(
            source_importance
        )

        threshold_table = threshold_analysis(
            X,
            shap_values,
            target,
        )

        all_thresholds.append(
            threshold_table
        )

        relationship_table = relationship_analysis(
            X,
            shap_values,
            target,
        )

        all_relationships.append(
            relationship_table
        )

        print(
            f"Calculating SHAP interactions for {target}..."
        )

        interaction_values = normalize_interactions(
            explainer.shap_interaction_values(
                X
            )
        )

        interaction_table = interaction_analysis(
            interaction_values,
            feature_names,
            target,
        )

        all_interactions.append(
            interaction_table
        )

        save_global_plot(
            global_importance,
            target,
            figures_dir
            / f"ai03_global_importance_{target}.png",
        )

        save_summary_plot(
            shap_values,
            X,
            target,
            figures_dir
            / f"ai03_summary_{target}.png",
        )

        save_interaction_plot(
            interaction_table,
            target,
            figures_dir
            / f"ai03_interactions_{target}.png",
        )

        for feature in CONTINUOUS_FEATURES:

            if feature not in X.columns:
                continue

            save_dependence_plot(
                feature,
                shap_values,
                X,
                target,
                figures_dir
                / f"ai03_dependence_{target}_{feature}.png",
            )

    global_importance = pd.concat(
        all_global_importance,
        ignore_index=True,
    )

    source_importance = pd.concat(
        all_source_importance,
        ignore_index=True,
    )

    threshold_results = pd.concat(
        all_thresholds,
        ignore_index=True,
    )

    interaction_rankings = pd.concat(
        all_interactions,
        ignore_index=True,
    )

    relationship_suggestions = pd.concat(
        all_relationships,
        ignore_index=True,
    )

    threshold_results = threshold_results.sort_values(
        [
            "target",
            "threshold_R2_on_SHAP",
        ],
        ascending=[
            True,
            False,
        ],
    )

    interaction_rankings = interaction_rankings.sort_values(
        [
            "target",
            "mean_abs_interaction_shap",
        ],
        ascending=[
            True,
            False,
        ],
    )

    relationship_suggestions = relationship_suggestions.sort_values(
        [
            "target",
            "threshold_R2_SHAP",
            "quadratic_R2_SHAP",
            "linear_R2_SHAP",
        ],
        ascending=[
            True,
            False,
            False,
            False,
        ],
    )

    global_importance.to_csv(
        tables_dir
        / "ai03_shap_global_importance.csv",
        index=False,
    )

    source_importance.to_csv(
        tables_dir
        / "ai03_source_covariate_shap_importance.csv",
        index=False,
    )

    threshold_results.to_csv(
        tables_dir
        / "ai03_threshold_screening.csv",
        index=False,
    )

    interaction_rankings.to_csv(
        tables_dir
        / "ai03_interaction_rankings.csv",
        index=False,
    )

    relationship_suggestions.to_csv(
        tables_dir
        / "ai03_relationship_suggestions.csv",
        index=False,
    )

    # AI03 does not retrain XGBoost.
    # Preserve AI02 performance as a provenance table.

    performance = pd.read_csv(
        performance_path
    )

    performance.to_csv(
        tables_dir
        / "ai03_ai02_model_performance_reference.csv",
        index=False,
    )

    metadata = {
        "source_ai02_run": str(
            ai02_run
        ),
        "source_feature_matrix": str(
            matrix_path
        ),
        "source_feature_matrix_md5": md5_file(
            matrix_path
        ),
        "targets": TARGETS,
        "continuous_features": CONTINUOUS_FEATURES,
        "n_subjects": int(
            X.shape[0]
        ),
        "n_encoded_features": int(
            X.shape[1]
        ),
        "random_state_for_shape_screening": RANDOM_STATE,
        "method": (
            "SHAP TreeExplainer applied to exact saved AI02 XGBoost models"
        ),
        "xgboost_retrained": False,
    }

    with open(
        output_dir
        / "ai03_run_metadata.json",
        "w",
        encoding="utf-8",
    ) as handle:

        json.dump(
            metadata,
            handle,
            indent=2,
        )

    print()
    print(
        "===== AI03 SHAP COMPLETE ====="
    )

    print()
    print(
        "Top source covariates:"
    )

    print(
        source_importance
        .groupby(
            "target",
            group_keys=False,
        )
        .head(5)
        .to_string(
            index=False
        )
    )

    print()
    print(
        "Output:",
        output_dir,
    )


if __name__ == "__main__":
    main()
