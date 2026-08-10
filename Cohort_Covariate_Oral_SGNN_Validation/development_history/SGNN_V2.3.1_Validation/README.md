# SGNN V2.3.1 Validation — Reference + XOR Gate

This package is a deliberately limited validation gate for SGNN V2.3.1. It runs only:

1. Reference oracle cohort
2. Nonlinear XOR oracle cohort

Do not extend V2.3.1 to the other stress tests until Reference and XOR are reviewed.

## What changed from V2.3

V2.3 proved that an explicit hierarchical interaction branch can learn the true `SMOKING_HISTORY × LIVER_METS` XOR relationship, but the same branch also created stable spurious interactions in Reference and changed the main-effect gate rankings.

V2.3.1 therefore separates main-effect and interaction decisions:

1. **Frozen V2.2 main-effect baseline** — existing V2.2 selection tables are treated as the baseline rather than using V2.3 main gates for final main-effect support.
2. **V2.3 interaction discovery** — the same hierarchical interaction model is fit.
3. **Held-out interaction ablation guard** — after each fit, one interaction at a time is zeroed on the untouched outer test fold without retraining.
4. **Repeat-level predictive evidence** — predictions are averaged across the 4 lambdas × 3 initializations within each CV repeat. An interaction must improve MSE in at least 4 of 5 repeats in full mode and have positive mean and median repeat-level delta MSE.
5. **Conditional main-effect refit** — only if an interaction is validated, its two parents and product are forced open and unpenalized in a second V2.2-style SGNN. Stochastic gates are applied only to the remaining candidate main effects.

The key ablation quantity is:

`DELTA_MSE = MSE_ablated - MSE_full`

Positive values mean the interaction improved held-out prediction.

## Required existing project files

The package assumes the original validation project already contains the oracle inputs and completed V2.2 results:

- `Reference/reference_sgnn_input_oracle.csv`
- `Nonlinear_XOR/nonlinear_xor_sgnn_input_oracle.csv`
- `Results/Reference_Oracle_V22/Tables/reference_oracle_v22_two_level_selection_diagnostic.csv`
- `Results/Nonlinear_XOR_Oracle_V22/Tables/nonlinear_xor_oracle_v22_v22_two_level_selection_diagnostic.csv`

V2.2 and V2.3 outputs are not modified.

## Smoke test

From the validation project root:

```bash
python SGNN_V2.3.1_Validation/main.py --run-mode smoke --threads-per-job 4
```

Smoke mode checks code paths only. It is not scientific output.

## Full Reference + XOR run

Run sequentially, one notebook at a time:

```bash
python SGNN_V2.3.1_Validation/main.py \
  --scenarios reference nonlinear_xor \
  --run-mode full \
  --threads-per-job 4
```

To run only one scenario:

```bash
python SGNN_V2.3.1_Validation/main.py \
  --scenarios nonlinear_xor \
  --run-mode full \
  --threads-per-job 4
```

## Results

V2.3.1 writes to separate folders:

- `Results/Reference_Oracle_V231/`
- `Results/Nonlinear_XOR_Oracle_V231/`

Important outputs include:

- `*_interaction_decision_v231.csv`
- `*_interaction_ablation_by_repeat.csv`
- `*_interaction_ablation_summary.csv`
- `*_conditional_gate_stability_summary.csv` when a validated interaction triggers the conditional refit
- `*_final_selection.csv`
- `*_validation_metrics.csv`
- `*_configuration.json`

## Prespecified V2.3.1 interaction rule

An interaction must first pass the unchanged V2.3 interaction-gate rule:

- top-5 frequency ≥ 0.50
- median interaction rank ≤ 5
- within-run null-interaction exceedance frequency ≥ 0.50
- lambda top-5 mean ≥ 0.50
- interaction is not a null interaction

It must also pass the V2.3.1 predictive guard:

- target-level predictive signal is positive
- mean repeat-level `DELTA_MSE` > 0
- median repeat-level `DELTA_MSE` > 0
- positive `DELTA_MSE` in at least 80% of repeats (4/5 in full mode)

No post-hoc delta-MSE magnitude threshold is tuned on Reference or XOR.

## Checkpoints

Interaction and conditional stages use separate V2.3.1 checkpoint files under each result directory. Smoke and full checkpoints are mode-specific. Re-running the same command resumes completed fits unless `--no-resume` is supplied.
