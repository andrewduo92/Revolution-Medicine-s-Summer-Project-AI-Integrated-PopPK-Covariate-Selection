# Frozen SGNN V2.4 integration

The Shiny application does **not** duplicate the validated SGNN V2.4 statistical core.
It uses `src/python/sgnn_v24_generic_runner.py` as a thin application wrapper around the
frozen modules already retained in:

```text
Cohort_Covariate_Oral_SGNN_Validation/SGNN_V2.4_Frozen_Validation/
  sgnn_v22_frozen_core.py
  sgnn_v231_core.py
  sgnn_v232_core.py
  sgnn_v24_core.py
```

The wrapper is responsible only for application plumbing:

- arbitrary ETA target names;
- arbitrary continuous/categorical source covariates;
- one-hot expansion of multi-level categorical variables;
- deterministic artificial-null generation;
- binary x binary interaction eligibility audit;
- standard output schema for Consensus/Shiny.

The frozen V2.4 selection thresholds are not tuned by the wrapper.

## Preflight

```bash
python src/python/sgnn_v24_generic_runner.py \
  --config projects/<project>/config/project.yml \
  --input projects/<project>/input/subject_level_ai_dataset.csv \
  --output projects/<project>/results/04_SGNN/Tables \
  --prepare-only
```

This creates:

```text
sgnn_v24_prepared_input.csv
sgnn_v24_feature_map.csv
sgnn_v24_interaction_prefilter_audit.csv
sgnn_v24_preparation_manifest.json
```

## Inspect the frozen core API

Because the frozen core is version-controlled separately, the wrapper can inspect its
public callable signatures without modifying it:

```bash
python src/python/inspect_frozen_sgnn_core.py \
  --frozen-core-dir ../Cohort_Covariate_Oral_SGNN_Validation/SGNN_V2.4_Frozen_Validation
```

If `sgnn_v24_core.py` exposes an unambiguous high-level `run*` function whose required
arguments match the generic application context, it is invoked automatically. Otherwise,
set the exact function name in the project YAML:

```yaml
sgnn:
  frozen_core_dir: /absolute/path/to/SGNN_V2.4_Frozen_Validation
  entrypoints:
    sgnn_v24_core: exact_function_name
```

This deliberately keeps any final API mapping as a **thin bridge** rather than rewriting
or changing the validated V2.4 method.
