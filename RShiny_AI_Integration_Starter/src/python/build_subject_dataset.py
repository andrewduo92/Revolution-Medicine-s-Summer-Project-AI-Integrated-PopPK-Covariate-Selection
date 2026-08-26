from __future__ import annotations

from pathlib import Path
import pandas as pd


def build_from_event_and_eta(
    event_file: str | Path,
    eta_file: str | Path,
    output_file: str | Path,
    id_column_event: str,
    id_column_eta: str,
    eta_columns: list[str],
    covariates: list[str],
    sort_columns: list[str] | None = None,
):
    """Create one row per subject without modifying source files.

    Covariates are taken from the first sorted event row for each subject.
    The caller should only pass baseline/time-invariant covariates here.
    """
    event = pd.read_csv(event_file)
    eta = pd.read_csv(eta_file)
    required_event = [id_column_event, *covariates]
    required_eta = [id_column_eta, *eta_columns]
    missing_event = [c for c in required_event if c not in event.columns]
    missing_eta = [c for c in required_eta if c not in eta.columns]
    if missing_event:
        raise ValueError(f"Event file missing columns: {missing_event}")
    if missing_eta:
        raise ValueError(f"ETA file missing columns: {missing_eta}")
    if eta[id_column_eta].duplicated().any():
        raise ValueError("ETA input must contain one row per subject.")

    sort_by = [id_column_event] + [c for c in (sort_columns or []) if c in event.columns and c != id_column_event]
    subject_cov = (
        event.sort_values(sort_by)
        .groupby(id_column_event, as_index=False, sort=False)
        .first()[[id_column_event, *covariates]]
        .rename(columns={id_column_event: "ID"})
    )
    eta_small = eta[[id_column_eta, *eta_columns]].rename(columns={id_column_eta: "ID"})
    merged = subject_cov.merge(eta_small, on="ID", how="inner", validate="one_to_one")
    if len(merged) != len(eta_small):
        raise ValueError("Not all ETA subjects matched the event-level cohort.")
    out = Path(output_file)
    out.parent.mkdir(parents=True, exist_ok=True)
    merged.to_csv(out, index=False)
    return out
