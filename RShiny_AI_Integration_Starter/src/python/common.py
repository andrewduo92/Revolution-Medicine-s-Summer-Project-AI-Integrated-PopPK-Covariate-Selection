from __future__ import annotations

import json
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd
import yaml


def load_config(path: str | Path) -> dict[str, Any]:
    path = Path(path).expanduser().resolve()

    with path.open("r", encoding="utf-8") as handle:
        cfg = yaml.safe_load(handle) or {}

    cfg["_config_path"] = str(path)
    return cfg


def resolve_config_path(cfg: dict[str, Any], value: str | Path) -> Path:
    """
    Resolve a path relative to the project YAML location.

    This is important because Shiny/Python may be launched from different
    working directories. Relative paths in project.yml should therefore be
    interpreted relative to project.yml, not relative to the shell cwd.
    """
    p = Path(value).expanduser()

    if p.is_absolute():
        return p.resolve()

    config_path = Path(cfg["_config_path"]).resolve()
    return (config_path.parent / p).resolve()


def project_root(cfg: dict[str, Any]) -> Path:
    return resolve_config_path(cfg, cfg["project"]["root"])


def result_dir(cfg: dict[str, Any], stage: str) -> Path:
    out = project_root(cfg) / "results" / stage
    out.mkdir(parents=True, exist_ok=True)
    return out


def table_dir(cfg: dict[str, Any], stage: str) -> Path:
    out = result_dir(cfg, stage) / "Tables"
    out.mkdir(parents=True, exist_ok=True)
    return out


def load_subject_data(cfg: dict[str, Any]) -> pd.DataFrame:
    path = resolve_config_path(
        cfg,
        cfg["input"]["subject_level_file"]
    )

    if not path.exists():
        raise FileNotFoundError(
            f"Subject-level AI dataset not found: {path}"
        )

    df = pd.read_csv(path)

    required = [
        cfg["input"]["id_column"],
        *cfg["ai"]["targets"],
    ]

    covariates = [
        *cfg["ai"].get("continuous_covariates", []),
        *cfg["ai"].get("categorical_covariates", []),
        *cfg["ai"].get("unscaled_numeric_covariates", []),
    ]

    required += covariates

    missing = [
        c for c in required
        if c not in df.columns
    ]

    if missing:
        raise ValueError(
            f"Dataset is missing configured columns: {missing}"
        )

    id_column = cfg["input"]["id_column"]

    if df[id_column].duplicated().any():
        raise ValueError(
            "AI input must contain one row per subject; "
            "duplicate IDs were found."
        )

    for target in cfg["ai"]["targets"]:
        values = pd.to_numeric(
            df[target],
            errors="coerce"
        )

        if not np.isfinite(values).all():
            raise ValueError(
                f"Target {target} contains missing/non-finite values."
            )

    return df


def feature_lists(
    cfg: dict[str, Any]
) -> tuple[list[str], list[str], list[str]]:

    continuous = list(
        cfg["ai"].get("continuous_covariates", [])
    )

    categorical = list(
        cfg["ai"].get("categorical_covariates", [])
    )

    unscaled = list(
        cfg["ai"].get("unscaled_numeric_covariates", [])
    )

    return (
        continuous,
        categorical,
        continuous + categorical + unscaled,
    )


def encode_features(
    df: pd.DataFrame,
    continuous: list[str],
    categorical: list[str]
):
    raw = df[continuous + categorical].copy()

    for col in continuous:
        raw[col] = pd.to_numeric(
            raw[col],
            errors="coerce"
        )
        raw[col] = raw[col].fillna(
            raw[col].median()
        )

    for col in categorical:
        raw[col] = (
            raw[col]
            .astype("string")
            .fillna("MISSING")
        )

    X = pd.get_dummies(
        raw,
        columns=categorical,
        drop_first=False,
        dtype=float,
    )

    feature_map = {}
    cat_sorted = sorted(
        categorical,
        key=len,
        reverse=True,
    )

    for encoded in X.columns:

        if encoded in continuous:
            feature_map[encoded] = encoded

        else:
            mapped = None

            for cat in cat_sorted:
                if encoded.startswith(cat + "_"):
                    mapped = cat
                    break

            feature_map[encoded] = mapped or encoded

    return X.astype(float), feature_map


def save_json(obj: Any, path: Path):
    with path.open(
        "w",
        encoding="utf-8"
    ) as handle:

        json.dump(
            obj,
            handle,
            indent=2,
            default=str,
        )
