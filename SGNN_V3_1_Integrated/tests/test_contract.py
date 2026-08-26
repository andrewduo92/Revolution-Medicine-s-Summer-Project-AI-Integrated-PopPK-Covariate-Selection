#!/usr/bin/env python3
from pathlib import Path
import sys

ROOT = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(ROOT))

from sgnn_v3 import _config_for_mode

c = _config_for_mode("full", 20260704, 2)
assert c.n_splits == 5
assert c.n_repeats == 5
assert c.network_seeds_per_fold == 3
assert c.lambda_grid == (0.01, 0.025, 0.05, 0.10)
assert c.main_config.hidden_dim == 24
assert c.main_config.dropout == 0.20
assert c.main_config.gate_noise_sd == 0.20
assert c.main_config.gate_init_probability == 0.88
assert c.main_config.predictor_max_epochs == 1200
assert c.main_config.predictor_patience == 120
assert c.main_config.pruning_ramp_epochs == 100
assert c.main_config.pruning_constant_epochs == 400
assert c.n_resamples == 20
assert c.subject_fraction == 0.80
assert c.population_n_folds == 5
assert c.fixed_lambda == 0.05
assert c.main_resample_stability_min == 0.70
assert c.interaction_resample_stability_min == 0.70
assert c.population_workers == 1
assert c.population_resample_seed_base == 20263200
assert c.population_network_seed_base == 20263300
print("SGNN V3.1 candidate method contract test passed.")
