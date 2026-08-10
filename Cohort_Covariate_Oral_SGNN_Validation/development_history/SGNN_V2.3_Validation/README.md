# SGNN V2.3 Validation Suite

SGNN V2.3 is a **separate candidate method** built on the frozen V2.2 training
framework. Keep the V2.2 folder and results unchanged for auditability.

## What changed from V2.2

V2.3 adds one model-level change: a **hierarchical binary–binary interaction
branch**. The candidate binary features are:

- `SEX_MALE`
- `PRIOR_IO`
- `PRIOR_DOCETAXEL`
- `SMOKING_HISTORY`
- `LIVER_METS`
- `NULL_BINARY_1` (interaction-null calibration)

For pair `(j,k)`, the interaction contribution is proportional to

`x_j * x_k * g_j * g_k * q_jk`

where `g_j` and `g_k` are the original parent feature gates and `q_jk` is a
pair-specific soft interaction gate. Thus an interaction can keep both parent
features useful even when either feature has weak marginal signal.

Everything else intentionally remains V2.2-like: inner-validation predictor
epoch selection, full outer-training refit, 100-epoch lambda ramp, 400 constant
pruning epochs, outer repeated CV, lambda grid, seeds, target-level OOF guard,
and the V2.2 main-feature stability thresholds.

Interaction stability supplements the inherited V2.2 main-feature rule through **strong hierarchy**: a stable interaction retains both non-null parent features. The target-level OOF signal guard still applies before any parent can be finally selected.

## Why a separate folder?

Do not mix V2.3 notebooks or checkpoints into `SGNN_V2.2_Validation/`. Separate
folders preserve method provenance and prevent accidental reuse of V2.2
checkpoints.

## Smoke test

```bash
python SGNN_V2.3_Validation/main.py --run-mode smoke
```

## Full sequential suite

```bash
python SGNN_V2.3_Validation/main.py --run-mode full
```

## Full controlled parallel suite

```bash
python SGNN_V2.3_Validation/main.py \
  --run-mode full \
  --parallel \
  --max-workers 2 \
  --threads-per-job 4
```

## Run only Reference + XOR first

Recommended before spending time on the full suite:

```bash
python SGNN_V2.3_Validation/main.py \
  --scenarios reference nonlinear_xor \
  --run-mode full
```

The scientific order is important: first confirm that the interaction branch
does not damage Reference, then evaluate whether it improves XOR. Only after
that should the remaining scenarios be run.

## Results

Each notebook writes to a distinct V2.3 directory:

- `Results/Reference_Oracle_V23/`
- `Results/High_IIV_Oracle_V23/`
- `Results/Linearly_Dependent_Oracle_V23/`
- `Results/Low_Frequency_Categorical_Oracle_V23/`
- `Results/Nonlinear_XOR_Oracle_V23/`
- `Results/Reduced_N50_Oracle_V23/`

V2.3 checkpoints are prefixed `v23_` and cannot be confused with V2.2.

## Important validation note

V2.3 was motivated by failure modes already observed in the original stress
scenarios, especially XOR. Therefore rerunning those same scenarios is an
**iterative regression/development test**, not a new independent formal
validation. A final method should later be assessed on newly simulated cohorts
with new random seeds.
