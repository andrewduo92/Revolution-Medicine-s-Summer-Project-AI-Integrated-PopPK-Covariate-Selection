from __future__ import annotations

import subprocess
import sys
import tempfile
from pathlib import Path

import pandas as pd
import yaml

ROOT = Path(__file__).resolve().parents[1]
RUNNER = ROOT / "src" / "python" / "sgnn_v24_generic_runner.py"
DATA = ROOT / "tests" / "demo_subject_level_ai_dataset.csv"


def main():
    with tempfile.TemporaryDirectory() as tmp:
        tmp = Path(tmp)
        core = tmp / "core"
        core.mkdir()
        for module in ("sgnn_v22_frozen_core", "sgnn_v231_core", "sgnn_v232_core"):
            (core / f"{module}.py").write_text("# smoke fixture\n")
        (core / "sgnn_v24_core.py").write_text(
            "import pandas as pd\n"
            "def run_generic_application(data, targets, real_features, output_dir, **kwargs):\n"
            "    rows=[]\n"
            "    for target in targets:\n"
            "        for i, feature in enumerate(real_features):\n"
            "            rows.append({'TARGET':target,'FEATURE':feature,'FEATURE_TYPE':'MAIN','V24_CLASS':'ROBUST' if i==0 else 'NOT_SUPPORTED'})\n"
            "    return pd.DataFrame(rows)\n"
        )
        cfg = {
            "project": {"name": "smoke", "root": str(tmp / "project")},
            "input": {"subject_level_file": str(DATA), "id_column": "ID"},
            "ai": {
                "targets": ["ETA_CL", "ETA_VC"],
                "continuous_covariates": ["AGE", "WT", "CRCL", "ALB"],
                "categorical_covariates": ["SEX"],
            },
            "sgnn": {"frozen_core_dir": str(core), "base_seed": 20260704},
        }
        config = tmp / "project.yml"
        config.write_text(yaml.safe_dump(cfg, sort_keys=False))
        out = tmp / "results"
        subprocess.run(
            [sys.executable, str(RUNNER), "--config", str(config), "--output", str(out), "--run-mode", "smoke"],
            check=True,
        )
        final = pd.read_csv(out / "sgnn_v24_final_evidence.csv")
        required = {"TARGET", "FEATURE", "FEATURE_TYPE", "V24_CLASS"}
        assert required.issubset(final.columns)
        assert set(final["TARGET"]) == {"ETA_CL", "ETA_VC"}
        print("SGNN generic runner smoke test passed.")


if __name__ == "__main__":
    main()
