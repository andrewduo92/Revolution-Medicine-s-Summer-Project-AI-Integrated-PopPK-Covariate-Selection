from __future__ import annotations

import argparse
import math
import re
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd
import yaml

from common import (
    load_config,
    load_subject_data,
    result_dir,
    table_dir,
)


STAGE_NAME = "06_AI_Model_Specification"

REQUIRED_CONSENSUS_COLUMNS = {
    "TARGET",
    "FEATURE",
    "FEATURE_TYPE",
}


# ---------------------------------------------------------------------
# Basic helpers
# ---------------------------------------------------------------------

def text_value(value: Any) -> str:
    if value is None:
        return ""

    if isinstance(value, float) and math.isnan(value):
        return ""

    return str(value).strip()


def as_bool(value: Any) -> bool:
    if isinstance(value, (bool, np.bool_)):
        return bool(value)

    return text_value(value).lower() in {
        "1",
        "true",
        "t",
        "yes",
        "y",
    }


def safe_name(value: Any) -> str:
    x = re.sub(
        r"[^A-Za-z0-9]+",
        "_",
        text_value(value),
    )

    x = re.sub(
        r"_+",
        "_",
        x,
    ).strip("_")

    return x or "unnamed"


def yaml_safe(value: Any) -> Any:
    if value is None:
        return None

    if isinstance(value, np.bool_):
        return bool(value)

    if isinstance(value, np.integer):
        return int(value)

    if isinstance(value, np.floating):
        value = float(value)

    if isinstance(value, float):
        if not math.isfinite(value):
            return None
        return value

    try:
        if pd.isna(value):
            return None
    except Exception:
        pass

    return value


# ---------------------------------------------------------------------
# Configuration helpers
# ---------------------------------------------------------------------

def configured_covariates(
    cfg: dict[str, Any],
) -> dict[str, list[str]]:

    ai = cfg.get("ai", {}) or {}

    return {
        "continuous": list(
            ai.get(
                "continuous_covariates",
                [],
            ) or []
        ),

        "categorical": list(
            ai.get(
                "categorical_covariates",
                [],
            ) or []
        ),

        "unscaled_numeric": list(
            ai.get(
                "unscaled_numeric_covariates",
                [],
            ) or []
        ),
    }


# ---------------------------------------------------------------------
# SGNN V3 feature mapping
# ---------------------------------------------------------------------

def load_v3_feature_map(
    cfg: dict[str, Any],
) -> dict[str, str]:

    """
    Optional.

    SGNN V3 uses encoded feature names such as:

        SEX__Male
        LIVER_METS__1

    while preserving:

        SOURCE_FEATURE = SEX
        SOURCE_FEATURE = LIVER_METS

    AI06 uses the V3 feature map if it exists.

    AI06 does NOT otherwise depend on SGNN internals.
    """

    path = (
        table_dir(
            cfg,
            "04_SGNN",
        )
        / "sgnn_v3_feature_map.csv"
    )

    if not path.exists():
        return {}

    feature_map = pd.read_csv(path)

    feature_column = next(
        (
            c
            for c in [
                "FEATURE",
                "ENCODED_FEATURE",
                "MODEL_FEATURE",
            ]
            if c in feature_map.columns
        ),
        None,
    )

    source_column = next(
        (
            c
            for c in [
                "SOURCE_FEATURE",
                "SOURCE_COVARIATE",
                "ORIGINAL_FEATURE",
            ]
            if c in feature_map.columns
        ),
        None,
    )

    if (
        feature_column is None
        or source_column is None
    ):
        return {}

    mapping = {}

    for _, row in feature_map.iterrows():

        feature = text_value(
            row.get(feature_column)
        )

        source = text_value(
            row.get(source_column)
        )

        if feature and source:
            mapping[feature] = source

    return mapping


def resolve_source_feature(
    feature: str,
    cfg: dict[str, Any],
    df: pd.DataFrame,
    feature_map: dict[str, str],
) -> str:

    # Preferred: use explicit SGNN V3 mapping.
    if feature in feature_map:
        return feature_map[feature]

    covariates = configured_covariates(cfg)

    configured = (
        covariates["continuous"]
        + covariates["categorical"]
        + covariates["unscaled_numeric"]
    )

    # Raw feature already exists.
    if (
        feature in configured
        or feature in df.columns
    ):
        return feature

    # Generic fallback for encoded names:
    #
    # SEX__Male       -> SEX
    # LIVER_METS__1   -> LIVER_METS

    for source in sorted(
        configured,
        key=len,
        reverse=True,
    ):

        if feature.startswith(
            source + "__"
        ):
            return source

        if feature.startswith(
            source + "_"
        ):
            return source

    return feature


def encoded_level(
    feature: str,
    source_feature: str,
) -> str:

    for separator in (
        "__",
        "_",
    ):

        prefix = (
            source_feature
            + separator
        )

        if feature.startswith(prefix):

            return feature[
                len(prefix):
            ]

    return ""


# ---------------------------------------------------------------------
# Covariate typing
# ---------------------------------------------------------------------

def covariate_kind(
    feature_type: str,
    feature: str,
    source_feature: str,
    cfg: dict[str, Any],
    df: pd.DataFrame,
) -> str:

    if feature_type == "INTERACTION":
        return "INTERACTION"

    covariates = configured_covariates(
        cfg
    )

    if (
        source_feature
        in covariates["continuous"]
        or source_feature
        in covariates["unscaled_numeric"]
    ):
        return "CONTINUOUS"

    if source_feature in covariates["categorical"]:

        if source_feature not in df.columns:
            return "UNKNOWN"

        n_levels = (
            df[source_feature]
            .dropna()
            .nunique()
        )

        encoded = (
            feature
            != source_feature
        )

        if n_levels <= 2:

            if encoded:
                return "BINARY_INDICATOR"

            return "BINARY"

        if encoded:
            return "CATEGORICAL_INDICATOR"

        return "CATEGORICAL"

    # Last-resort inference if configuration
    # does not explicitly classify it.

    if source_feature in df.columns:

        series = df[source_feature]

        if pd.api.types.is_numeric_dtype(
            series
        ):

            n_levels = (
                series
                .dropna()
                .nunique()
            )

            if n_levels <= 2:
                return "BINARY"

            return "CONTINUOUS"

        n_levels = (
            series
            .dropna()
            .nunique()
        )

        if n_levels <= 2:
            return "BINARY"

        return "CATEGORICAL"

    return "UNKNOWN"


# ---------------------------------------------------------------------
# Continuous reference values
# ---------------------------------------------------------------------

def reference_value(
    source_feature: str,
    kind: str,
    cfg: dict[str, Any],
    df: pd.DataFrame,
) -> float | None:

    if kind != "CONTINUOUS":
        return None

    references = (
        cfg
        .get(
            "poppk",
            {},
        )
        .get(
            "covariate_reference_values",
            {},
        )
        or {}
    )

    # Preferred:
    # explicitly configured reference.
    if source_feature in references:

        value = float(
            references[
                source_feature
            ]
        )

        if not math.isfinite(value):
            raise ValueError(
                "Non-finite configured "
                f"reference for {source_feature}"
            )

        return value

    # Generic fallback:
    # observed subject-level median.
    if source_feature not in df.columns:
        return None

    x = pd.to_numeric(
        df[source_feature],
        errors="coerce",
    )

    x = x[
        np.isfinite(x)
    ]

    if x.empty:
        return None

    return float(
        x.median()
    )


# ---------------------------------------------------------------------
# Functional-form selection
# ---------------------------------------------------------------------

def functional_form(
    kind: str,
    source_feature: str,
    reference: float | None,
    df: pd.DataFrame,
) -> str:

    if kind == "CONTINUOUS":

        if (
            source_feature
            not in df.columns
            or reference is None
        ):
            return "UNRESOLVED_CONTINUOUS"

        values = pd.to_numeric(
            df[source_feature],
            errors="coerce",
        )

        values = values[
            np.isfinite(values)
        ]

        # Positive-valued continuous covariates
        # default to a centered power model.
        if (
            not values.empty
            and (values > 0).all()
            and reference > 0
        ):
            return "POWER_CENTERED"

        # Allows variables that contain zero
        # or negative values.
        return "LINEAR_CENTERED"

    if kind in {
        "BINARY",
        "BINARY_INDICATOR",
    }:
        return "EXPONENTIAL_BINARY"

    if kind in {
        "CATEGORICAL",
        "CATEGORICAL_INDICATOR",
    }:
        return "CATEGORICAL_K_MINUS_1"

    if kind == "INTERACTION":
        return "INTERACTION_REVIEW"

    return "UNRESOLVED"


# ---------------------------------------------------------------------
# Categorical levels
# ---------------------------------------------------------------------

def categorical_levels(
    series: pd.Series,
) -> list[str]:

    values = []

    for value in series.dropna():

        value = text_value(value)

        if value:
            values.append(value)

    return sorted(
        set(values)
    )


def level_information(
    feature: str,
    source_feature: str,
    kind: str,
    df: pd.DataFrame,
) -> tuple[str, str]:

    if source_feature not in df.columns:
        return "", ""

    if kind not in {
        "BINARY",
        "BINARY_INDICATOR",
        "CATEGORICAL",
        "CATEGORICAL_INDICATOR",
    }:
        return "", ""

    levels = categorical_levels(
        df[source_feature]
    )

    encoded = encoded_level(
        feature,
        source_feature,
    )

    # Example:
    #
    # feature = SEX__Male
    # source  = SEX
    #
    # effect level = Male

    if encoded:

        effect = encoded

        others = [
            x
            for x in levels
            if x != encoded
        ]

        reference = (
            others[0]
            if len(others) == 1
            else ""
        )

        return effect, reference

    # Generic deterministic behavior for
    # raw binary columns.

    if len(levels) == 2:

        return (
            levels[1],
            levels[0],
        )

    return "", ""


# ---------------------------------------------------------------------
# NLME specification helpers
# ---------------------------------------------------------------------

def theta_name(
    parameter: str,
    feature: str,
) -> str:

    return (
        "theta_"
        + safe_name(feature).lower()
        + "_"
        + safe_name(parameter).lower()
    )


def effect_expression(
    theta: str,
    source_feature: str,
    form: str,
    reference: float | None,
    effect_level: str,
    df: pd.DataFrame,
) -> str:

    if (
        form == "POWER_CENTERED"
        and reference is not None
    ):

        return (
            f"{theta} * "
            f"log({source_feature} / "
            f"{reference:.12g})"
        )

    if (
        form == "LINEAR_CENTERED"
        and reference is not None
    ):

        return (
            f"{theta} * "
            f"({source_feature} - "
            f"{reference:.12g})"
        )

    if form == "EXPONENTIAL_BINARY":

        if effect_level:

            # Preserve the source-column data type.
            #
            # Numeric binary variable:
            #   LIVER_METS == 1
            #
            # Character categorical variable:
            #   SEX == 'Male'

            if (
                source_feature in df.columns
                and pd.api.types.is_numeric_dtype(
                    df[source_feature]
                )
            ):
                try:
                    numeric_level = float(effect_level)

                    if numeric_level.is_integer():
                        level_literal = str(
                            int(numeric_level)
                        )
                    else:
                        level_literal = (
                            f"{numeric_level:.12g}"
                        )

                except ValueError:
                    level_literal = repr(
                        effect_level
                    )

            else:
                level_literal = repr(
                    effect_level
                )

            return (
                f"{theta} * "
                f"I({source_feature} == "
                f"{level_literal})"
            )

        return (
            f"{theta} * "
            f"{source_feature}"
        )

    if form == "CATEGORICAL_K_MINUS_1":

        return (
            "K-1 indicator effects for "
            f"{source_feature}; "
            "AI07 generates level-specific "
            "theta terms."
        )

    if form == "INTERACTION_REVIEW":

        return (
            "Scientific review required "
            "before NLME interaction equation "
            "is generated."
        )

    return ""


def specification_action(
    feature_type: str,
    kind: str,
    consensus_auto_test: bool,
    parameter: str,
    form: str,
) -> tuple[str, bool, str]:

    if not parameter:

        return (
            "NOT_TESTED",
            True,
            "ETA target is not mapped "
            "to a PopPK parameter.",
        )

    if feature_type == "INTERACTION":

        return (
            "SCIENTIFIC_REVIEW",
            True,
            "Interaction evidence is retained, "
            "but the NLME interaction equation "
            "must be reviewed before fitting.",
        )

    if (
        kind == "UNKNOWN"
        or form.startswith("UNRESOLVED")
    ):

        return (
            "NOT_TESTED",
            True,
            "Covariate type or functional form "
            "could not be resolved safely.",
        )

    if kind in {
        "CATEGORICAL",
        "CATEGORICAL_INDICATOR",
    }:

        return (
            "SCIENTIFIC_REVIEW",
            True,
            "Multi-level categorical effect "
            "requires explicit reference-level "
            "review.",
        )

    if consensus_auto_test:

        return (
            "AUTO_TEST",
            False,
            "Eligible for automatic "
            "single-effect challenge in AI07.",
        )

    return (
        "SCIENTIFIC_REVIEW",
        True,
        "Consensus retained candidate but "
        "did not prioritize automatic testing.",
    )


def candidate_id(
    target: str,
    parameter: str,
    feature: str,
) -> str:

    parameter_name = (
        parameter
        if parameter
        else "UNMAPPED"
    )

    return (
        safe_name(target)
        + "__"
        + safe_name(parameter_name)
        + "__"
        + safe_name(feature)
    )


# ---------------------------------------------------------------------
# Main AI06 runner
# ---------------------------------------------------------------------

def run(
    cfg: dict[str, Any],
) -> pd.DataFrame:

    consensus_file = (
        table_dir(
            cfg,
            "05_Consensus",
        )
        / "stage_06_candidate_covariates.csv"
    )

    if not consensus_file.exists():

        raise FileNotFoundError(
            "AI06 requires:\n"
            f"{consensus_file}"
        )

    candidates = pd.read_csv(
        consensus_file
    )

    missing = (
        REQUIRED_CONSENSUS_COLUMNS
        - set(candidates.columns)
    )

    if missing:

        raise ValueError(
            "Consensus handoff missing "
            f"required columns: {sorted(missing)}"
        )

    if candidates.empty:

        raise ValueError(
            "No Stage-06 eligible "
            "consensus candidates were found."
        )

    # One row per subject.
    subject_data = load_subject_data(
        cfg
    )

    # Optional SGNN V3 encoded-feature mapping.
    feature_map = load_v3_feature_map(
        cfg
    )

    target_map = (
        cfg
        .get(
            "poppk",
            {},
        )
        .get(
            "eta_target_map",
            {},
        )
        or {}
    )

    if not target_map:

        raise ValueError(
            "project.yml must define "
            "poppk.eta_target_map"
        )

    candidates = candidates.copy()

    candidates[
        "FEATURE_TYPE"
    ] = (
        candidates[
            "FEATURE_TYPE"
        ]
        .fillna("MAIN")
        .astype(str)
        .str.upper()
    )

    rows = []
    audit_rows = []

    for _, row in candidates.iterrows():

        target = text_value(
            row["TARGET"]
        )

        feature = text_value(
            row["FEATURE"]
        )

        feature_type = (
            text_value(
                row["FEATURE_TYPE"]
            ).upper()
            or "MAIN"
        )

        parent_1 = text_value(
            row.get(
                "PARENT_1",
                "",
            )
        )

        parent_2 = text_value(
            row.get(
                "PARENT_2",
                "",
            )
        )

        parameter = text_value(
            target_map.get(
                target,
                "",
            )
        )

        # -------------------------------------------------------------
        # Interaction
        # -------------------------------------------------------------

        if feature_type == "INTERACTION":

            source_feature = ""

            kind = "INTERACTION"

            reference = None

            effect_level = ""

            reference_level = ""

        # -------------------------------------------------------------
        # Main effect
        # -------------------------------------------------------------

        else:

            source_feature = (
                resolve_source_feature(
                    feature,
                    cfg,
                    subject_data,
                    feature_map,
                )
            )

            kind = covariate_kind(
                feature_type,
                feature,
                source_feature,
                cfg,
                subject_data,
            )

            reference = reference_value(
                source_feature,
                kind,
                cfg,
                subject_data,
            )

            (
                effect_level,
                reference_level,
            ) = level_information(
                feature,
                source_feature,
                kind,
                subject_data,
            )

        form = functional_form(
            kind,
            source_feature,
            reference,
            subject_data,
        )

        theta = theta_name(
            parameter
            if parameter
            else target,
            feature,
        )

        expression = effect_expression(
            theta,
            source_feature,
            form,
            reference,
            effect_level,
            subject_data,
        )

        consensus_auto_test = as_bool(
            row.get(
                "AUTO_TEST",
                False,
            )
        )

        (
            test_action,
            requires_review,
            reason,
        ) = specification_action(
            feature_type,
            kind,
            consensus_auto_test,
            parameter,
            form,
        )

        cid = candidate_id(
            target,
            parameter,
            feature,
        )

        result = row.to_dict()

        result.update(
            {
                "CANDIDATE_ID": cid,

                "PARAMETER":
                    parameter,

                "SOURCE_FEATURE":
                    source_feature,

                "MODEL_COVARIATE":
                    source_feature,

                "COVARIATE_KIND":
                    kind,

                "FUNCTIONAL_FORM":
                    form,

                "REFERENCE_VALUE":
                    reference,

                "REFERENCE_LEVEL":
                    reference_level,

                "EFFECT_LEVEL":
                    effect_level,

                "THETA_NAME":
                    theta,

                "INITIAL_THETA":
                    0.0,

                "EFFECT_EXPRESSION":
                    expression,

                "TEST_ACTION":
                    test_action,

                "REQUIRES_REVIEW":
                    requires_review,

                "AI06_REASON":
                    reason,

                "PARENT_1":
                    parent_1,

                "PARENT_2":
                    parent_2,
            }
        )

        rows.append(result)

        if test_action == "AUTO_TEST":
            status = "READY"

        elif test_action == "SCIENTIFIC_REVIEW":
            status = "REVIEW"

        else:
            status = "BLOCKED"

        audit_rows.append(
            {
                "CANDIDATE_ID":
                    cid,

                "TARGET":
                    target,

                "PARAMETER":
                    parameter,

                "FEATURE":
                    feature,

                "FEATURE_TYPE":
                    feature_type,

                "SOURCE_FEATURE":
                    source_feature,

                "STATUS":
                    status,

                "TEST_ACTION":
                    test_action,

                "MESSAGE":
                    reason,
            }
        )

    specification = pd.DataFrame(
        rows
    )

    audit = pd.DataFrame(
        audit_rows
    )

    # -----------------------------------------------------------------
    # Output directories
    # -----------------------------------------------------------------

    stage_root = result_dir(
        cfg,
        STAGE_NAME,
    )

    tables_dir = (
        stage_root
        / "Tables"
    )

    manifest_dir = (
        stage_root
        / "Manifests"
    )

    tables_dir.mkdir(
        parents=True,
        exist_ok=True,
    )

    manifest_dir.mkdir(
        parents=True,
        exist_ok=True,
    )

    # -----------------------------------------------------------------
    # CSV outputs
    # -----------------------------------------------------------------

    specification_file = (
        tables_dir
        / "ai06_candidate_model_specification.csv"
    )

    automatic_file = (
        tables_dir
        / "ai06_automatic_test_plan.csv"
    )

    review_file = (
        tables_dir
        / "ai06_scientific_review_plan.csv"
    )

    audit_file = (
        tables_dir
        / "ai06_specification_audit.csv"
    )

    specification.to_csv(
        specification_file,
        index=False,
    )

    specification.loc[
        specification[
            "TEST_ACTION"
        ].eq("AUTO_TEST")
    ].to_csv(
        automatic_file,
        index=False,
    )

    specification.loc[
        specification[
            "TEST_ACTION"
        ].eq("SCIENTIFIC_REVIEW")
    ].to_csv(
        review_file,
        index=False,
    )

    audit.to_csv(
        audit_file,
        index=False,
    )

    # -----------------------------------------------------------------
    # YAML manifest
    # -----------------------------------------------------------------

    manifest_columns = [
        "CANDIDATE_ID",
        "TARGET",
        "PARAMETER",
        "FEATURE",
        "SOURCE_FEATURE",
        "FEATURE_TYPE",
        "PARENT_1",
        "PARENT_2",
        "COVARIATE_KIND",
        "FUNCTIONAL_FORM",
        "REFERENCE_VALUE",
        "REFERENCE_LEVEL",
        "EFFECT_LEVEL",
        "THETA_NAME",
        "INITIAL_THETA",
        "EFFECT_EXPRESSION",
        "TEST_ACTION",
        "REQUIRES_REVIEW",
        "AI06_REASON",
        "CONSENSUS_RANK",
        "CONSENSUS_SCORE",
        "CONSENSUS_STRENGTH",
        "N_SUPPORTING_METHODS",
    ]

    manifest_columns = [
        x
        for x in manifest_columns
        if x in specification.columns
    ]

    effects = []

    for record in (
        specification[
            manifest_columns
        ]
        .to_dict(
            orient="records"
        )
    ):

        effects.append(
            {
                key: yaml_safe(value)
                for key, value
                in record.items()
            }
        )

    manifest = {
        "stage":
            "AI06_MODEL_SPECIFICATION",

        "version":
            "1.0.1",

        "config_path":
            cfg.get(
                "_config_path",
                "",
            ),

        "source_consensus_file":
            str(consensus_file),

        "subject_level_file":
            str(
                cfg
                .get(
                    "input",
                    {},
                )
                .get(
                    "subject_level_file",
                    "",
                )
            ),

        "eta_target_map":
            {
                str(k): str(v)
                for k, v
                in target_map.items()
            },

        "rules": {
            "continuous_positive_default":
                "POWER_CENTERED",

            "continuous_nonpositive_default":
                "LINEAR_CENTERED",

            "binary_default":
                "EXPONENTIAL_BINARY",

            "multilevel_categorical_default":
                "CATEGORICAL_K_MINUS_1",

            "interaction_default":
                "INTERACTION_REVIEW",

            "new_effect_initial_theta":
                0.0,

            "fitting_performed":
                False,
        },

        "candidate_effects":
            effects,
    }

    manifest_file = (
        manifest_dir
        / "ai06_model_specification.yml"
    )

    with manifest_file.open(
        "w",
        encoding="utf-8",
    ) as handle:

        yaml.safe_dump(
            manifest,
            handle,
            sort_keys=False,
            allow_unicode=True,
        )

    # -----------------------------------------------------------------
    # Console summary
    # -----------------------------------------------------------------

    n_auto = int(
        specification[
            "TEST_ACTION"
        ]
        .eq("AUTO_TEST")
        .sum()
    )

    n_review = int(
        specification[
            "TEST_ACTION"
        ]
        .eq("SCIENTIFIC_REVIEW")
        .sum()
    )

    n_blocked = int(
        specification[
            "TEST_ACTION"
        ]
        .eq("NOT_TESTED")
        .sum()
    )

    print(
        "=" * 80,
        flush=True,
    )

    print(
        "AI06 model specification complete",
        flush=True,
    )

    print(
        f"Candidates: {len(specification)}",
        flush=True,
    )

    print(
        f"Automatic tests: {n_auto}",
        flush=True,
    )

    print(
        f"Scientific review: {n_review}",
        flush=True,
    )

    print(
        f"Blocked/not tested: {n_blocked}",
        flush=True,
    )

    print(
        f"Specification: {specification_file}",
        flush=True,
    )

    print(
        f"Manifest: {manifest_file}",
        flush=True,
    )

    print(
        "=" * 80,
        flush=True,
    )

    return specification


# ---------------------------------------------------------------------
# Command-line entry point
# ---------------------------------------------------------------------

def main() -> None:

    parser = argparse.ArgumentParser(
        description=(
            "AI06: translate AI consensus evidence "
            "into an auditable PopPK model "
            "specification. No nlmixr2 fitting "
            "is performed."
        )
    )

    parser.add_argument(
        "--config",
        required=True,
        help="Project YAML configuration file.",
    )

    args = parser.parse_args()

    cfg = load_config(
        Path(args.config)
    )

    run(cfg)


if __name__ == "__main__":
    main()
