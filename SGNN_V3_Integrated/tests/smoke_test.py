#!/usr/bin/env python3
from __future__ import annotations

import subprocess
import sys
import tempfile
from pathlib import Path

import pandas as pd

ROOT = Path(__file__).resolve().parents[1]
CONFIG = ROOT / "example" / "project.yml"

with tempfile.TemporaryDirectory(prefix="sgnn_v3_smoke_") as td:
    out = Path(td)
    cmd = [
        sys.executable,
        str(ROOT / "sgnn_v3.py"),
        "--config", str(CONFIG),
        "--output", str(out),
        "--run-mode", "smoke",
        "--device", "cpu",
    ]
    subprocess.run(cmd, check=True, cwd=ROOT)

    final_path = out / "sgnn_v3_final_evidence.csv"
    consensus_path = out / "sgnn_v3_consensus_evidence.csv"
    signal_path = out / "v3_target_signal.csv"
    interaction_path = out / "v3_stage3_interaction_population_stability.csv"

    for path in [final_path, consensus_path, signal_path, interaction_path]:
        assert path.exists(), f"Missing expected output: {path.name}"

    final = pd.read_csv(final_path)
    required = {
        "TARGET", "FEATURE", "FEATURE_TYPE", "V3_CLASS", "FINAL_SELECTED_V3",
        "TARGET_HAS_PREDICTIVE_SIGNAL", "PARENT_1", "PARENT_2",
    }
    assert required.issubset(final.columns), sorted(required - set(final.columns))
    assert set(final["V3_CLASS"]).issubset({"ROBUST", "UNCERTAIN", "NOT_SUPPORTED"})
    assert set(final["FEATURE_TYPE"]).issubset({"MAIN", "INTERACTION"})

    signal = pd.read_csv(signal_path).set_index("TARGET")
    assert bool(signal.loc["ETA_CL", "TARGET_HAS_PREDICTIVE_SIGNAL"])
    assert not bool(signal.loc["ETA_VC", "TARGET_HAS_PREDICTIVE_SIGNAL"])

    # The demo deliberately places STUDY before ID; successful OOF aggregation proves
    # the configured id_column is used rather than assuming the first CSV column is ID.
    preds = pd.read_csv(out / "v3_stage1_main_predictions.csv")
    assert preds["ID"].astype(str).str.startswith("100").any()

    # A real interaction path must be present so smoke mode exercises population auditing.
    interactions = pd.read_csv(interaction_path)
    assert not interactions.empty
    assert interactions["INTERACTION"].str.contains("__X__", regex=False).any()

print("SGNN V3 smoke test passed.")
