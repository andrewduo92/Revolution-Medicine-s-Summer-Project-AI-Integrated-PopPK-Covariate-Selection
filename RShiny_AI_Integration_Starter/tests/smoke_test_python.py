from pathlib import Path
import sys
import tempfile
import yaml

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT / "src" / "python"))
from common import load_config, load_subject_data, encode_features


def main():
    demo = ROOT / "tests" / "demo_subject_level_ai_dataset.csv"
    if not demo.exists():
        import subprocess
        subprocess.run([sys.executable, str(ROOT / "tests" / "make_demo_data.py")], check=True)
    with tempfile.TemporaryDirectory() as td:
        project = Path(td) / "project"
        project.mkdir()
        cfg = {
            "project": {"name": "smoke", "root": str(project)},
            "input": {"subject_level_file": str(demo), "id_column": "ID"},
            "ai": {"targets": ["ETA_CL", "ETA_VC"], "continuous_covariates": ["AGE", "WT", "CRCL", "ALB"], "categorical_covariates": ["SEX"]},
        }
        cfg_path = project / "config.yml"
        cfg_path.write_text(yaml.safe_dump(cfg), encoding="utf-8")
        loaded = load_config(cfg_path)
        df = load_subject_data(loaded)
        X, fmap = encode_features(df, cfg["ai"]["continuous_covariates"], cfg["ai"]["categorical_covariates"])
        assert len(df) == 100
        assert X.shape[0] == 100
        assert "WT" in fmap.values()
        print("Smoke test passed.")


if __name__ == "__main__":
    main()
