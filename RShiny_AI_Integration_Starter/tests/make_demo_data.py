from pathlib import Path
import numpy as np
import pandas as pd

rng = np.random.default_rng(20260811)
n = 100
wt = rng.normal(70, 10, n)
crcl = rng.normal(90, 18, n)
age = rng.normal(62, 9, n)
sex = rng.choice(["Female", "Male"], size=n)
alb = rng.normal(3.8, 0.4, n)
eta_cl = 0.75*np.log(wt/70) + 0.50*np.log(crcl/90) + rng.normal(0, 0.20, n)
eta_vc = rng.normal(0, 0.20, n)
df = pd.DataFrame({"ID": np.arange(1, n+1), "ETA_CL": eta_cl, "ETA_VC": eta_vc, "AGE": age, "WT": wt, "CRCL": crcl, "ALB": alb, "SEX": sex})
out = Path(__file__).resolve().parents[1] / "tests" / "demo_subject_level_ai_dataset.csv"
df.to_csv(out, index=False)
print(out)
