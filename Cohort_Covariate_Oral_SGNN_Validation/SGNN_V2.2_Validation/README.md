# SGNN V2.2 Validation Suite

This folder contains the frozen SGNN V2.2 implementation and six oracle-validation notebooks.
It is designed to sit directly inside `Cohort_Covariate_Oral_SGNN_Validation/`.

## Contents

- `sgnn_v22_core.py`: shared frozen training implementation.
- `notebooks/`: Reference, High-IIV, linear-dependence, low-frequency, nonlinear-XOR, and Reduced-N50 notebooks.
- `main.py`: one-command batch runner.
- `logs/`: text logs produced by the runner.
- `executed/`: executed notebook copies with outputs.
- `run_summaries/`: CSV summaries of each batch run.

The cohort folders (`Reference/`, `High_IIV/`, and so on) and `Results/` remain at the project root. Existing V1 and V2.1 files are not moved or overwritten.

## First test the suite

```bash
cd ~/AI-integrated-PopPK-model/Cohort_Covariate_Oral_SGNN_Validation
python SGNN_V2.2_Validation/main.py --run-mode smoke
```

Smoke mode only checks that all code paths work. It is not a scientific validation run.

## Full sequential run (recommended)

```bash
python SGNN_V2.2_Validation/main.py --run-mode full
```

The notebooks resume from scenario-specific checkpoints.

## Full controlled parallel run

```bash
python SGNN_V2.2_Validation/main.py   --run-mode full   --parallel   --max-workers 2   --threads-per-job 4
```

Reference executes first. The remaining scenarios then run with at most two independent Jupyter kernels at once.

Do not launch all six notebooks simultaneously on the current 16-logical-CPU Posit node. Each full notebook performs 600 fits, and unrestricted concurrency can oversubscribe CPU and memory. Two notebooks with four PyTorch/BLAS threads each is the conservative starting point.

## Run selected scenarios

```bash
python SGNN_V2.2_Validation/main.py   --scenarios nonlinear_xor low_frequency reduced_n50   --run-mode full   --parallel   --max-workers 2
```

## Other commands

```bash
python SGNN_V2.2_Validation/main.py --list
python SGNN_V2.2_Validation/main.py --run-mode full --dry-run
python SGNN_V2.2_Validation/main.py --scenarios high_iiv --run-mode full
```

Use `--no-resume` only when deliberately starting new checkpoints. Existing result directories are isolated by scenario and end in `_V22`.
