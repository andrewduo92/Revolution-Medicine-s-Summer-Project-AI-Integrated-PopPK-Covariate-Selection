#!/usr/bin/env python3
from __future__ import annotations
import tempfile
from pathlib import Path
import numpy as np
import pandas as pd
import yaml
import sys

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))
from sgnn_v3 import _read_yaml, prepare_data

rng = np.random.default_rng(7)
n = 80
smoke = rng.binomial(1, 0.45, n)
liver = rng.binomial(1, 0.35, n)
df = pd.DataFrame({
    'ID': np.arange(1, n+1),
    'ETA_CL': rng.normal(size=n),
    'ETA_VC': rng.normal(size=n),
    'AGE': rng.normal(60, 8, n),
    'WT': rng.normal(70, 10, n),
    'CRCL': rng.normal(90, 15, n),
    'SEX': np.where(rng.binomial(1, 0.5, n), 'Male', 'Female'),
    'PRIOR_IO': rng.binomial(1, 0.5, n),
    'PRIOR_DOCETAXEL': rng.binomial(1, 0.5, n),
    'SMOKING_HISTORY': smoke,
    'LIVER_METS': liver,
    'ECOG': rng.binomial(1, 0.5, n),
    'DEPENDENT_GROUP': smoke + liver,
})
with tempfile.TemporaryDirectory(prefix='v3_struct_') as td:
    td=Path(td)
    data=td/'d.csv'; df.to_csv(data,index=False)
    cfg={
      'input': {'subject_level_file': str(data), 'id_column':'ID'},
      'ai': {
        'targets':['ETA_CL','ETA_VC'],
        'continuous_covariates':['AGE','WT','CRCL'],
        'categorical_covariates':['SEX','PRIOR_IO','PRIOR_DOCETAXEL','SMOKING_HISTORY','LIVER_METS'],
        'unscaled_numeric_covariates':['ECOG','DEPENDENT_GROUP'],
      },
      'sgnn': {
        'interaction_covariates':['SEX','PRIOR_IO','PRIOR_DOCETAXEL','SMOKING_HISTORY','LIVER_METS'],
        'permuted_null_source':'WT',
        'population_stratify_by':['SMOKING_HISTORY','LIVER_METS'],
      }
    }
    cp=td/'c.yml'; cp.write_text(yaml.safe_dump(cfg,sort_keys=False))
    prepared=prepare_data(_read_yaml(cp),cp,td/'out')
    assert len(prepared.real_features)==10, prepared.real_features
    assert len(prepared.real_interaction_pairs)==10, prepared.real_interaction_pairs
    assert len(prepared.null_interaction_pairs)==5, prepared.null_interaction_pairs
    residual=(prepared.X['DEPENDENT_GROUP']-prepared.X['SMOKING_HISTORY__1']-prepared.X['LIVER_METS__1']).abs().max()
    assert residual==0, residual
    assert 'DEPENDENT_GROUP' not in prepared.continuous_features
print('SGNN V3 structured numeric/interactions contract test passed.')
