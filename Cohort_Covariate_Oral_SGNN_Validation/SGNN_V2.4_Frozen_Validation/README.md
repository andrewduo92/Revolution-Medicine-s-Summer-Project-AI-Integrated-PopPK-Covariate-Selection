# SGNN V2.4 Frozen Validation

This package completes held-out validation of the frozen SGNN V2.4 method on:

- High IIV
- Linearly Dependent
- Low Frequency Categorical

The V2.4 method is not retuned here. Each scenario executes three frozen stages in order:

1. **V2.3.1** — interaction discovery + held-out ablation + conditional refit, anchored to the completed V2.2 scenario result.
2. **V2.3.2** — 20 x 80% subject-composition audit; filter-only interaction validation.
3. **V2.4** — interaction-conditioned (when applicable) main-effect population audit with Robust / Uncertain / Not-supported evidence tiers.

Full-mode settings remain frozen from development:
- V2.3.1: 5 folds x 5 repeats x 4 lambdas x 3 initializations.
- V2.3.2: 20 subject subsamples, 80% without replacement, fixed lambda 0.05, 70% population-stability cutoff.
- V2.4: same 20 subject compositions, fixed lambda 0.05, 70% robust cutoff.
- Sequential execution only.
- Default 4 CPU threads per active notebook.

## Required prior files

The existing completed V2.2 scenario tables must remain in:
- `Results/High_IIV_Oracle_V22/Tables/`
- `Results/Linearly_Dependent_Oracle_V22/Tables/`
- `Results/Low_Frequency_Categorical_Oracle_V22/Tables/`

The scenario input files must remain in their existing scenario directories.

## Run smoke

```bash
python SGNN_V2.4_Frozen_Validation/main.py --run-mode smoke --threads-per-job 4
```

## Run one scenario at a time

```bash
python SGNN_V2.4_Frozen_Validation/main.py --scenarios high_iiv --run-mode full --threads-per-job 4
python SGNN_V2.4_Frozen_Validation/main.py --scenarios linearly_dependent --run-mode full --threads-per-job 4
python SGNN_V2.4_Frozen_Validation/main.py --scenarios low_frequency --run-mode full --threads-per-job 4
```

## Resume from a later stage

If V2.3.1 completed and you need to restart at V2.3.2:

```bash
python SGNN_V2.4_Frozen_Validation/main.py --scenarios high_iiv --run-mode full --start-stage v232 --threads-per-job 4
```

Existing per-stage checkpoints are resumed by default.

## Linearly dependent scoring

The model rule is unchanged. Only evaluation is group-aware because the exact causal support is non-identifiable. The primary ETA_CL pass requires:
- WT and CRCL robust,
- at least two of `SMOKING_HISTORY`, `LIVER_METS`, `DEPENDENT_GROUP` robust,
- no robust features outside those five,
- positive target signal.

The V2.4 notebook writes `linearly_dependent_oracle_v24_group_aware_validation_metrics.csv`.
