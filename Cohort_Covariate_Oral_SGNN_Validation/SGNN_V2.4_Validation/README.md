# SGNN V2.4 Validation

Targeted development package for **Nonlinear XOR** and **Reduced N=50**.

## Why V2.4 exists

V2.3.2 showed that subject-composition resampling dramatically improved specificity:
false interactions disappeared in XOR and N50, and the false N50 ALB/TARGET_LESION_SUM signal was no longer robust. However, the V2.3.2 main-effect audit was too conservative because it ignored the validated interaction structure during resampling and forced every V2.3.1 candidate into a binary selected/rejected decision.

V2.4 changes only the main-effect population-stability stage.

## Frozen components

V2.4 does **not** change or retune:

- V2.2 predictor/pruning design;
- V2.3.1 interaction architecture and conditional-refit implementation;
- V2.3.2 interaction-resampling decisions;
- 20 subject resamples;
- 80% sampling without replacement;
- smoking x liver stratification when feasible;
- fixed lambda = 0.05;
- 5 folds per subject composition;
- within-resample median rank <= 5;
- top-5 frequency >= 0.60;
- within-run null exceedance >= 0.60;
- across-resample robust threshold >= 0.70.

## V2.4 change

For each target and each subject resample:

1. Read the completed V2.3.2 validated interactions.
2. If an interaction is validated, force both parents and the interaction product open and unpenalized.
3. Run V2.2-style stochastic gates only on the remaining main effects.
4. If no interaction is validated, use the ordinary V2.2 main-effect audit.
5. Aggregate main-effect support across the same 20 subject compositions used in V2.3.2.

## Population evidence tiers

- `ROBUST_INTERACTION_PARENT`: parent of a V2.3.2 validated interaction.
- `ROBUST_MAIN`: V2.3.1 candidate selected in at least 70% of V2.4 subject compositions.
- `UNCERTAIN_V231_CANDIDATE`: V2.3.1 candidate that does not reach 70% population robustness.
- `NOT_V231_CANDIDATE`: not discovered by V2.3.1; V2.4 cannot promote it.
- `REJECTED_NO_TARGET_SIGNAL`: target-level guard is negative.

Only ROBUST categories count as `FINAL_SELECTED_V24`. UNCERTAIN features are deliberately retained in reporting rather than being mislabeled as known-null effects.

## Required prior results

For each scenario V2.4 requires completed:

- `Results/*_V231/Tables/*_v231_final_selection.csv`
- `Results/*_V231/Tables/*_v231_target_signal_rule.csv`
- `Results/*_V232/Tables/*_v232_interaction_filter_v232.csv`

## Scenarios

- `nonlinear_xor`
- `reduced_n50`

## Smoke test

```bash
python SGNN_V2.4_Validation/main.py --run-mode smoke --threads-per-job 4
```

## XOR only

```bash
python SGNN_V2.4_Validation/main.py \
  --scenarios nonlinear_xor \
  --run-mode full \
  --threads-per-job 4
```

## Reduced N50 only

```bash
python SGNN_V2.4_Validation/main.py \
  --scenarios reduced_n50 \
  --run-mode full \
  --threads-per-job 4
```

## Both, sequentially

```bash
python SGNN_V2.4_Validation/main.py \
  --scenarios nonlinear_xor reduced_n50 \
  --run-mode full \
  --threads-per-job 4
```

Results are written to:

- `Results/Nonlinear_XOR_Oracle_V24/`
- `Results/Reduced_N50_Oracle_V24/`
