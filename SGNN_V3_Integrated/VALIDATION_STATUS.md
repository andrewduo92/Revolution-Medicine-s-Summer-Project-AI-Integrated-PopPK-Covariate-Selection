# SGNN V3 validation status

SGNN V3.0.1 is an integrated production implementation derived from the frozen SGNN V2.2-V2.4 scientific workflow.

## Preserved in full mode

- V2.2 neural architecture and training/pruning settings
- V2.2 repeated-CV/lambda/initialization grid
- V2.2 target predictive-signal guard
- V2.2 rank/null/lambda feature-stability rule
- V2.3.1 hierarchical binary interaction architecture
- V2.3.1 held-out ablation requirements
- strong-hierarchy conditional main refit
- V2.3.2 20 x 80% subject-composition audit
- V2.3.2 fixed lambda 0.05 and 70% stability threshold
- V2.4 interaction-conditioned main-effect population audit
- robust / uncertain / not-supported interpretation

## New V3 implementation adaptations

These are intentionally visible because they require regression validation:

1. generic K-1 encoding of arbitrary categorical covariates plus unscaled numeric/ordinal roles;
2. explicit source-level binary-interaction whitelist after 2x2 cell screening;
3. configurable permuted-null source and optional generic population strata instead of fixed Smoking x Liver names;
4. one integrated Python orchestration instead of scenario-specific notebooks;
5. standardized application/consensus output schema.

## Required before declaring V3 validated

Run V3 full mode against the frozen oracle scenario suite and compare V3 with frozen V2.4 for:

- target predictive-signal decisions;
- V2.3.1 main candidates;
- V2.3.1 interaction candidates;
- V2.3.2 interaction stability;
- V2.4/V3 main population stability;
- final ROBUST / UNCERTAIN / NOT_SUPPORTED classifications;
- known documented boundary cases (rare categorical effects and N=50).

Until that regression suite passes, describe V3 as **ready for integration/testing**, not as a newly validated method.


## V3.0.1 regression correction

V3.0.1 adds explicit `unscaled_numeric_covariates`, `interaction_covariates`, and `permuted_null_source` configuration. These were required after the Linear Dependence regression test showed that automatic K-1 encoding of the 0/1/2 `DEPENDENT_GROUP`, broadening its interaction eligibility, and permuting AGE rather than WT changed the frozen scenario definition. Population-audit ranks now use the frozen V2.3.2/V2.4 `method="min"` convention. High-IIV regression had already passed; Linear Dependence must be rerun with V3.0.1.
