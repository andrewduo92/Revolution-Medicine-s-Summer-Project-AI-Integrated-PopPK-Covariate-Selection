# SGNN V3 Integrated PopPK Covariate Screening

SGNN V3.0.1 is a **single application-facing SGNN workflow** that consolidates the scientific lineage of SGNN V2.2, V2.3.1, V2.3.2, and V2.4 behind one command.

It is intended for subject-level PopPK AI data containing one row per subject, one or more ETA targets, and candidate covariates.

> **Validation status:** V3 is a new integrated/generic implementation. Full-mode thresholds and core training settings are inherited from the frozen V2.x method, but the generic categorical encoding, interaction-pair whitelist, optional generic population stratification, and single orchestration layer require regression/oracle revalidation before V3 is described as validated for production use.

## What V3 does

A single run executes:

1. **Input preparation**
   - validates one row per subject;
   - reads arbitrary ETA targets;
   - reads arbitrary continuous/categorical covariates plus numeric features that must remain unscaled;
   - K-1 encodes categorical covariates while preserving explicitly unscaled numeric/ordinal features;
   - adds four artificial null controls;
   - screens binary x binary interaction pairs for usable 2x2 cells.

2. **Main-effect discovery / target guard**
   - V2.2 fixed-open-gate predictor learning;
   - fixed pruning phase;
   - repeated OOF CV across the prespecified lambda grid;
   - target predictive-signal guard;
   - main-effect rank/null/lambda stability.

3. **Interaction discovery**
   - V2.3.1 hierarchical binary interactions;
   - interaction gate stability;
   - held-out interaction ablation;
   - conditional main-effect refit when an interaction survives.

4. **Population interaction stability**
   - V2.3.2-style subject-composition resampling;
   - fixed lambda 0.05;
   - held-out ablation inside resamples;
   - 70% full-mode population-stability requirement.

5. **Population main-effect stability**
   - V2.4-style main audit;
   - validated interaction parents/products are forced open;
   - remaining main effects are re-screened across the same subject compositions.

6. **Final evidence**
   - `ROBUST`
   - `UNCERTAIN`
   - `NOT_SUPPORTED`

Only `ROBUST` is final SGNN support for consensus.

## Full-mode frozen settings

Full mode preserves the key frozen settings:

- 5 outer folds
- 5 repeats
- 3 network initializations per fold/lambda
- lambda grid: `0.01, 0.025, 0.05, 0.10`
- 2 hidden layers x 24 ReLU units
- dropout: `0.20`
- stochastic gate noise SD: `0.20`
- initial gate probability: `0.88`
- predictor max epochs: `1200`
- predictor patience: `120`
- pruning: `100` ramp + `400` constant epochs
- target signal:
  - overall pooled OOF R2 > 0
  - median lambda pooled OOF R2 > 0
  - at least 75% of lambdas have positive R2
- main feature screen:
  - top-5 frequency >= 0.50
  - median rank <= 5
  - within-run null-max exceedance >= 0.50
  - lambda top-5 mean >= 0.50
- V2.3.1 interaction predictive guard:
  - mean repeat delta-MSE > 0
  - median repeat delta-MSE > 0
  - positive repeat fraction >= 0.80
- V2.3.2/V2.4 population audit:
  - 20 deterministic 80% subject subsamples
  - 5 folds
  - fixed lambda `0.05`
  - robust population frequency >= `0.70`
  - within-resample top-5 >= `0.60`
  - within-resample null-max exceedance >= `0.60`
  - interaction positive-fold ablation fraction >= `0.80`

`smoke` mode deliberately uses small settings and is **only a software/code-path test**.

## Input YAML

See `example/project.yml`.

Minimum structure:

```yaml
input:
  subject_level_file: subject_level.csv
  id_column: ID

ai:
  targets:
    - ETA_CL
    - ETA_VC
  continuous_covariates:
    - AGE
    - WT
    - CRCL
    - ALB
  categorical_covariates:
    - SEX
    - SMOKING
    - LIVER_METS
  unscaled_numeric_covariates: []
  excluded_columns: []

sgnn:
  base_seed: 20260704
  device: auto
  null_seed: 20260704
  min_interaction_cell_count: 2
  interaction_covariates: []
  permuted_null_source: WT
  population_stratify_by: []
```

Paths in the YAML are resolved relative to the YAML file itself.


### Unscaled numeric features

Use `ai.unscaled_numeric_covariates` for numeric/ordinal features that must enter the SGNN in their raw numeric representation and must not be standardized. This is important for exact structural relations such as `DEPENDENT_GROUP = SMOKING_HISTORY + LIVER_METS`. These features are not interaction-eligible unless represented separately as categorical/binary variables.

### Interaction whitelist

`sgnn.interaction_covariates` optionally restricts V2.3.1 interaction discovery to named **source categorical covariates**. If omitted, all encoded categorical indicators are eligible. For frozen-oracle regression, set this list explicitly to reproduce the original prespecified binary interaction universe.

### Permuted null source

`sgnn.permuted_null_source` chooses the real feature used to construct the permuted null control. If omitted, V3.0.1 uses `WT` when available, otherwise the first continuous feature. Frozen V2.4 oracle regression should use `WT`.

### Population stratification

`population_stratify_by` is optional. It contains **source-column names**, not encoded feature names. Example:

```yaml
sgnn:
  population_stratify_by:
    - SMOKING
    - LIVER_METS
```

If the joint strata cannot support stratified sampling/folding, V3 falls back to deterministic unstratified sampling/K-fold CV.

This is one of the generic V3 adaptations that must be included in V3 revalidation.

## Interaction scope

V3 currently supports the interaction class that was developed in V2.3/V2.4: **binary x binary interactions**.

Categorical variables are K-1 encoded into binary indicators. V3 does not automatically add continuous x continuous or continuous x categorical interactions; doing so would expand the validated method class and should be separately developed/validated.

Indicators from the same source categorical variable are not paired with each other.

Artificial-null interactions are used for calibration and can never become biological `ROBUST` interaction evidence.

## Run

Set the PyTorch-capable Python environment if needed:

```bash
export SGNN_PYTHON=/opt/python/3.12/bin/python
```

Prepare only:

```bash
$SGNN_PYTHON sgnn_v3.py \
  --config example/project.yml \
  --output results/sgnn_v3 \
  --prepare-only
```

Smoke test:

```bash
$SGNN_PYTHON sgnn_v3.py \
  --config example/project.yml \
  --output results/sgnn_v3_smoke \
  --run-mode smoke \
  --device cpu
```

Full scientific run:

```bash
$SGNN_PYTHON sgnn_v3.py \
  --config path/to/project.yml \
  --output path/to/results/04_SGNN/Tables \
  --run-mode full
```

Or use the shell wrapper:

```bash
./run_sgnn_v3.sh path/to/project.yml path/to/results/04_SGNN/Tables full
```

## Primary outputs

- `sgnn_v3_final_evidence.csv` — detailed final main + interaction evidence
- `sgnn_v3_consensus_evidence.csv` — application/consensus contract
- `sgnn_v3_run_manifest.json` — exact run configuration and V3 generalization notes
- `sgnn_v3_preparation_manifest.json` — encoded input summary
- `sgnn_v3_feature_map.csv` — encoded-to-source mapping
- `sgnn_v3_interaction_prefilter_audit.csv` — real-real vs null-calibration interaction eligibility
- `v3_target_signal.csv` — target predictive-signal guard
- stage-specific gate, prediction, ablation, candidate, and population-stability tables

## Consensus contract

`sgnn_v3_consensus_evidence.csv` contains:

```text
TARGET
FEATURE
FEATURE_TYPE
METHOD
RANK
SCORE
STABILITY
SUPPORT
EVIDENCE_CLASS
PARENT_1
PARENT_2
SOURCE_FEATURE
PARENT_1_SOURCE
PARENT_2_SOURCE
```

For SGNN V3:

- `SUPPORT = TRUE` only for `ROBUST` evidence;
- `UNCERTAIN` remains visible but is not full SGNN support;
- interactions remain explicit rows and are not converted into artificial parent support in the consensus table.

## Important interpretation rule

SGNN V3 is a **covariate-screening and stability tool**, not the final PopPK model-selection authority. Candidate main effects/interactions should return to the NLME workflow for pharmacometric parameterization, fit comparison, diagnostics, uncertainty assessment, and scientific review.

## Source lineage

Execution uses:

- `sgnn_v22_frozen_core.py` — frozen V2.2 main-effect training machinery
- `sgnn_v3_interaction_core.py` — V2.3.1 interaction/conditional machinery adapted only to accept an explicit generic interaction-pair whitelist
- `sgnn_v3.py` — integrated generic V3 orchestration

Original uploaded V2.3.1/V2.3.2/V2.4 cores are retained under `reference/` for traceability.
