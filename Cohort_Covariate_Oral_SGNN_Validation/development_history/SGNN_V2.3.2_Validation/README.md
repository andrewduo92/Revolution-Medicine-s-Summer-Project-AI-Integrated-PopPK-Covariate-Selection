# SGNN V2.3.2 Validation — XOR + Reduced N50

V2.3.2 is a **filter-only subject-composition stability audit** layered on top of completed SGNN V2.3.1 results. It is intentionally limited to the two development scenarios that directly test the remaining specificity problem:

- `nonlinear_xor`: true `SMOKING_HISTORY × LIVER_METS` interaction should remain reproducible when subjects change.
- `reduced_n50`: cohort-specific false main effects/interactions (for example ALB in earlier versions) should become less reproducible when subjects change.

## What is unchanged

V2.3.2 reuses the frozen V2.2 main-effect core and V2.3.1 interaction architecture/ablation machinery. It does not change the hidden layers, gate initialization, pruning schedule, interaction set, or the completed V2.3.1 candidate discoveries.

## New V2.3.2 layer

Full mode performs **20 deterministic 80% subject subsamples without replacement**. Subsampling is stratified by the joint `SMOKING_HISTORY × LIVER_METS` cells when feasible, preserving broad scenario structure while changing which subjects are present.

Inside each subject subsample:

- fixed audit lambda: `0.05` (middle of the original grid; not re-tuned),
- 5-fold OOF evaluation,
- one deterministic network seed per fold,
- V2.2 main-only SGNN stability audit,
- V2.3 interaction SGNN stability + held-out ablation audit.

A main feature is positive within a resample when median rank <= 5, top-5 frequency >= 0.60, and same-run null-max exceedance >= 0.60.

An interaction is positive within a resample when it passes the analogous gate criteria, has pooled OOF `DeltaMSE = MSE_ablated - MSE_full > 0`, and improves prediction in at least 80% of folds.

Across subject subsamples, a candidate is called **V2.3.2 resampling-stable** when selected in at least **70% (14/20)** of subsamples.

## Critical filter-only rule

V2.3.2 **cannot add a feature or interaction that V2.3.1 did not select**. It can only remove V2.3.1 discoveries that fail subject-composition stability.

Final feature support is therefore:

`V2.3.1 final feature` AND (`resampling-stable main feature` OR `parent of a resampling-stable V2.3.1 interaction`), behind the unchanged V2.3.1 target-signal guard.

The 70% cutoff and all audit settings are prespecified before examining V2.3.2 XOR/N50 outcomes and should not be moved after the run.

## Required existing project files

V2.3.2 expects the original oracle datasets plus completed V2.3.1 tables under:

- `Results/Nonlinear_XOR_Oracle_V231/Tables/`
- `Results/Reduced_N50_Oracle_V231/Tables/`

## Smoke test

```bash
python SGNN_V2.3.2_Validation/main.py --run-mode smoke --threads-per-job 4
```

## Recommended first scientific run

Run XOR first:

```bash
python SGNN_V2.3.2_Validation/main.py \
  --scenarios nonlinear_xor \
  --run-mode full \
  --threads-per-job 4
```

Then N50:

```bash
python SGNN_V2.3.2_Validation/main.py \
  --scenarios reduced_n50 \
  --run-mode full \
  --threads-per-job 4
```

Or run both sequentially:

```bash
python SGNN_V2.3.2_Validation/main.py \
  --scenarios nonlinear_xor reduced_n50 \
  --run-mode full \
  --threads-per-job 4
```

## Results

- `Results/Nonlinear_XOR_Oracle_V232/`
- `Results/Reduced_N50_Oracle_V232/`

Checkpoints are written after every completed subject resample, so interrupted full runs can resume.
