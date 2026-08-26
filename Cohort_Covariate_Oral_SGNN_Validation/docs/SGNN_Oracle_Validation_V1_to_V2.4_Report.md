---
output:
  html_document: default
  pdf_document: default
---
# SGNN Oracle Covariate-Selection Validation Report

## Development from the Original Oracle SGNN to V2.2 and Frozen V2.4

**Project:** AI-Integrated Population PK Model  
**Validation project:** `Cohort_Covariate_Oral_SGNN_Validation`  
**Final method status:** **SGNN V2.4 frozen**  
**Primary use:** Machine-learning-assisted covariate screening for population PK model development

---

## 1. Executive summary

This project developed and stress-tested a stochastic-gate neural network (SGNN) workflow for identifying covariates associated with population pharmacokinetic (PopPK) random-effect targets.

The validation strategy used controlled simulated oral PopPK cohorts in which the true covariate relationships were known. The SGNN was therefore evaluated under **oracle conditions**, meaning that the model was supplied with the true subject-level total ETA targets rather than estimated empirical Bayes estimates (EBEs).

The project progressed through three major stages:

1. **Original Oracle SGNN (V1)**  
   Established the initial repeated-cross-validation SGNN and feature-stability framework.

2. **SGNN V2.2**  
   Improved the training and pruning design by separating predictor learning from stochastic-gate sparsification and introduced stronger within-run null-feature calibration.

3. **SGNN V2.4**  
   Added explicit interaction discovery, held-out interaction ablation, subject-composition stability testing, interaction-conditioned main-effect evaluation, and a robust/uncertain interpretation for small or information-limited cohorts.

Across the completed validation suite, the frozen V2.4 method demonstrated the following behavior:

| Validation scenario | Final interpretation |
|---|---|
| Reference, N=100 | Main-effect benchmark passed |
| High IIV | Correctly abstained when predictive signal was not stable |
| Linearly dependent | Recovered the identifiable signal subspace |
| Low-frequency categorical | Recovered strong continuous effects but missed 5%-prevalence categorical effects |
| Nonlinear XOR | Exactly recovered the true nonlinear interaction structure |
| Reduced N=50 | Preserved high specificity but could not uniquely resolve all weaker effects |
| ETA_VC negative control | No final covariates selected across scenarios |

The final conclusion is that **SGNN V2.4 is suitable as a covariate-screening and prioritization tool, not as an autonomous final covariate-model selector**.

Two operating limitations should be documented explicitly:

- very rare categorical effects may not be recoverable;
- small cohorts may not contain enough information to distinguish weaker true effects from cohort-specific proxies.

Final covariate inclusion should therefore remain a pharmacometric decision supported by nonlinear mixed-effects model testing, parameter precision, goodness-of-fit diagnostics, visual predictive checks, bootstrap analysis, and scientific plausibility.

---

# 2. Validation objective

The validation project was created to answer a sequence of increasingly difficult questions:

1. Can the SGNN recover known covariates when supplied with the true subject-level ETA target?
2. Can it avoid selecting covariates for a target known to contain no covariate signal?
3. Does feature recovery remain stable when unexplained variability increases?
4. Can the method handle exact collinearity and non-identifiability?
5. Can it identify very low-prevalence categorical effects?
6. Can it recognize a relationship that exists only through a nonlinear interaction?
7. What happens when the cohort size is reduced?
8. Can false discoveries that appear stable under repeated cross-validation be distinguished from relationships stable across changes in subject composition?

The project intentionally separated **model-development questions** from **pharmacometric confirmation**.

The SGNN is used to generate and prioritize candidate relationships. It does not replace the final NLME covariate-model development workflow.

---

# 3. Reference oral PopPK simulation

## 3.1 Structural model

The reference cohort contains:

- `N = 100` subjects;
- one oral dose of 100 units;
- observation times at approximately 0.5, 1, 2, 4, 8, 12, and 24 hours;
- a two-compartment oral model;
- first-order absorption;
- interindividual variability on CL and Vc;
- covariate effects on CL only.

The typical structural parameters are:

| Parameter | Typical value | Covariate effects | IIV |
|---|---:|---|---:|
| KA | 1.0 h^-1 | None | None |
| CL | 5.0 | WT, CRCL, SMOKING_HISTORY, LIVER_METS | log-SD 0.20 in Reference |
| Vc | 20.0 | None | log-SD 0.20 |
| Q | 3.0 | None | None |
| Vp | 30.0 | None | None |

The true clearance model is:

```text
CL_i =
5
× (WT_i / 70)^0.75
× (CRCL_i / 90)^0.50
× 1.20^SMOKING_HISTORY_i
× 1.30^LIVER_METS_i
× exp(ETA_CL_IIV_i)
```

Therefore, the known active covariates for the reference `ETA_CL` target are:

```text
WT
CRCL
SMOKING_HISTORY
LIVER_METS
```

No covariates affect Vc.

`ETA_VC` is therefore used as a **negative-control target**.

---

# 4. Oracle ETA definitions

The reference truth dataset separates the known systematic covariate contribution from unexplained interindividual variability.

For clearance:

```text
ETA_CL_COV_TRUE
    = log(CL_TYP_TRUE / TVCL)

ETA_CL_IIV_TRUE
    = unexplained simulated CL random effect

ETA_CL_TOTAL_TRUE
    = ETA_CL_COV_TRUE + ETA_CL_IIV_TRUE
    = log(CL_INDIVIDUAL_TRUE / TVCL)
```

For central volume, there are no simulated covariate effects:

```text
ETA_VC_TOTAL_TRUE = ETA_VC_IIV_TRUE
```

The oracle SGNN input uses:

```text
ETA_CL = ETA_CL_TOTAL_TRUE
ETA_VC = ETA_VC_TOTAL_TRUE
```

This isolates the machine-learning method from EBE estimation error, shrinkage, structural model misspecification, and concentration-level noise.

The results in this report therefore describe **oracle covariate-selection behavior**.

They should not automatically be interpreted as the expected performance of an EBE-based production workflow.

---

# 5. Candidate covariates

The primary candidate feature set included:

```text
AGE
WT
CRCL
ALB
ALT
AST
HGB
TARGET_LESION_SUM
SEX_MALE
PRIOR_IO
PRIOR_DOCETAXEL
SMOKING_HISTORY
LIVER_METS
ECOG
```

Artificial null variables were also generated during SGNN analysis:

```text
NULL_NORMAL_1
NULL_NORMAL_2
NULL_BINARY_1
NULL_PERMUTED_WT
```

These null variables were not part of the simulated biological truth.

Their purpose was to provide an internal empirical reference for distinguishing potentially meaningful gate behavior from noise-feature behavior.

---

# 6. Validation scenarios

Six controlled scenarios were used.

Each scenario was designed to modify a specific aspect of the Reference cohort while preserving other components whenever possible.

---

## 6.1 Reference

### Purpose

Establish the normal-condition benchmark.

### Design

- `N = 100`
- normal CL IIV;
- four true CL covariates:
  - WT;
  - CRCL;
  - SMOKING_HISTORY;
  - LIVER_METS;
- no true Vc covariates.

### Expected result

```text
ETA_CL:
WT
CRCL
SMOKING_HISTORY
LIVER_METS

ETA_VC:
None
```

---

## 6.2 High IIV

### Purpose

Determine whether the SGNN appropriately abstains when unexplained variability overwhelms recoverable systematic covariate signal.

### Design

The Reference subjects and covariates were preserved.

Only CL IIV was changed.

The original CL IIV log-SD was:

```text
0.20
```

The High-IIV design used approximately:

```text
CL IIV CV = 120%
```

with:

```text
omega_high = sqrt(log(1 + 1.20^2))
```

The original standard-normal CL random draws were recovered and rescaled so that the scenario remained paired subject-by-subject.

All true covariate effects remained unchanged.

`ETA_VC` remained unchanged.

### Scientific question

Can the method avoid creating a confident covariate model when the target itself is not predictably recoverable?

---

## 6.3 Linearly dependent

### Purpose

Test SGNN behavior when exact support is mathematically non-identifiable.

### Design

The Reference subjects, ETAs, and original covariates were retained.

A new feature was added:

```text
DEPENDENT_GROUP =
SMOKING_HISTORY + LIVER_METS
```

Therefore:

```text
SMOKING_HISTORY
LIVER_METS
DEPENDENT_GROUP
```

form a three-column block with matrix rank 2.

`DEPENDENT_GROUP` is not independently causal.

It is an exact algebraic proxy for the two causal binary variables.

### Primary evaluation

Exact causal feature labels are not identifiable in this scenario.

The appropriate success criterion is:

```text
WT
CRCL
+
any two members of:
{
  SMOKING_HISTORY,
  LIVER_METS,
  DEPENDENT_GROUP
}
```

This is referred to as **group-aware span recovery**.

---

## 6.4 Low-frequency categorical

### Purpose

Test the sensitivity of SGNN to true categorical covariates with very low prevalence.

### Design

The true CL effect sizes were unchanged.

However:

```text
SMOKING_HISTORY positive = 5 / 100
LIVER_METS positive      = 5 / 100
```

The positive sets were deliberately disjoint.

Thus the scenario isolates **prevalence** rather than changing effect magnitude.

### Scientific question

Can a true effect be detected when only five subjects carry the category?

---

## 6.5 Nonlinear XOR

### Purpose

Test whether the SGNN can identify a signal that cannot be represented adequately as independent additive main effects.

### Design

The binary cells were balanced:

```text
SMOKING_HISTORY × LIVER_METS

00 = 25 subjects
01 = 25 subjects
10 = 25 subjects
11 = 25 subjects
```

An XOR effect was applied:

```text
XOR_STATUS = 1
when exactly one of
SMOKING_HISTORY or LIVER_METS = 1
```

The joint effect was:

```text
1.30 CL multiplier
```

when XOR was positive.

No standalone Smoking or Liver-Mets main effect was simulated.

WT and CRCL retained their normal continuous effects.

Critically, `XOR_STATUS` itself was not supplied as an SGNN input.

The method had to discover the relationship through the original two variables.

---

## 6.6 Reduced N=50

### Purpose

Evaluate the effect of reduced sample size and subject-composition instability.

### Design

A deterministic stratified subset of 50 Reference subjects was selected.

Stratification used:

```text
SMOKING_HISTORY
LIVER_METS
SEX
```

No ETA outcome was used for subject selection.

For selected subjects:

- covariates were unchanged;
- ETA values were unchanged;
- effect sizes were unchanged;
- IIV values were unchanged.

Only the population size changed:

```text
N = 100 → N = 50
```

---

# 7. Original Oracle SGNN: V1

## 7.1 Architecture

The original oracle SGNN used stochastic feature gates:

```text
g_j = sigmoid(a_j + epsilon_j)
```

with approximately:

```text
epsilon_j ~ Normal(0, 0.2)
```

The gated feature inputs were passed through a neural network with:

```text
2 hidden layers
24 ReLU units per hidden layer
dropout = 0.20
```

The optimization objective combined predictive MSE and a gate penalty:

```text
Loss = MSE + lambda × mean(gates)
```

The full validation grid used:

```text
5 CV folds
× 5 repeats
× 4 lambda values
× 3 network initializations
```

or:

```text
300 fits per target
600 fits per scenario
```

for the two ETA targets.

---

## 7.2 Original target-level signal rule

A target was considered predictively usable when:

1. pooled out-of-fold R² was greater than zero;
2. median-lambda pooled R² was greater than zero;
3. at least 75% of lambdas had positive R².

This target-level guard became an important component of all later SGNN versions.

---

## 7.3 Original feature-stability logic

The original feature-stability logic included evidence such as:

- top-five selection frequency;
- median rank;
- gate-score stability;
- comparison with artificial null features;
- consistency across lambda values.

Final selection required both:

```text
TARGET SIGNAL
AND
FEATURE STABILITY
```

This two-level concept proved valuable throughout the project.

---

# 8. Original Oracle V1 results

The initial oracle experiment established several important behaviors.

## 8.1 Reference

Approximate pooled ETA_CL R²:

```text
0.393
```

Recovered:

```text
WT
CRCL
SMOKING_HISTORY
LIVER_METS
```

`ETA_VC` remained negative and selected no covariates.

This established that the SGNN could recover the known reference support under favorable oracle conditions.

---

## 8.2 High IIV

Approximate ETA_CL R²:

```text
-0.151
```

No covariates were selected.

This was interpreted as an appropriate failure of the **target signal rule**, not an inappropriate feature-selection failure.

---

## 8.3 Linearly dependent

Approximate ETA_CL R²:

```text
0.393
```

A valid group-aware representation was recovered, including WT, CRCL, and members of the dependent Smoking/Liver signal block.

This demonstrated the importance of separating **causal-label recovery** from **identifiable-subspace recovery**.

---

## 8.4 Nonlinear XOR

Approximate ETA_CL R²:

```text
0.150
```

The original main-effect SGNN did not recover the true XOR structure reliably.

It selected a mixture of real continuous effects and proxy/noise features.

This became the strongest motivation for explicit interaction modeling.

---

## 8.5 Reduced N=50

Approximate ETA_CL R²:

```text
0.143
```

The small cohort produced unstable support and a false ALB association.

This suggested that repeated cross-validation on one small cohort was insufficient to characterize **population-composition stability**.

---

## 8.6 Low frequency

The 5%-prevalence Smoking and Liver-Mets effects were not reliably recovered.

This identified rare categorical effects as an early limitation.

---

# 9. Why V2 was needed

The V1 SGNN demonstrated that the general framework was viable, but the stochastic-gate magnitude could depend on when pruning occurred during training.

This raised a methodological problem:

> A gate value from one training run should not be compared directly with a gate value from another run if the predictor and sparsification phases ended at different effective training stages.

V2 development therefore focused on making gate behavior more comparable across:

- folds;
- seeds;
- lambda values;
- runs.

---

# 10. V2.1 development

V2.1 introduced a predictor warmup and training-ramp concept.

However, pruning duration remained variable.

On the Reference cohort, true features could be rejected because raw gate-score variability reflected differing selected training epochs rather than genuine instability.

The important lesson was:

> gate magnitude should not be treated as a calibrated probability of biological truth.

This motivated V2.2.

---

# 11. SGNN V2.2

V2.2 became the frozen **main-effect baseline**.

## 11.1 Predictor-learning phase

All gates were initially frozen at a common mostly-open value:

```text
initial gate probability ≈ 0.88
```

An inner validation set selected the number of predictor-training epochs.

The gate parameters were not allowed to prune features during this phase.

---

## 11.2 Full outer-training refit

After selecting predictor duration, the predictor was refit using the complete outer-training fold while gates remained fixed.

---

## 11.3 Fixed pruning phase

Every fit then received the same pruning budget:

```text
100 lambda-ramp epochs
+
400 constant-lambda epochs
=
500 pruning epochs
```

This made the final gate scores substantially more comparable across fits.

---

## 11.4 V2.2 feature evidence

V2.2 removed raw gate-score SD as a hard eligibility criterion.

Instead, a feature had to show:

```text
top-5 frequency ≥ 0.50

median rank ≤ 5

within-run null-max exceedance frequency ≥ 0.50

mean lambda-specific top-5 frequency ≥ 0.50
```

The target-level V1 rule remained unchanged.

Final logic:

```text
TARGET_HAS_PREDICTIVE_SIGNAL
AND
V2.2_FEATURE_STABILITY
```

---

# 12. V2.2 validation results

## 12.1 Reference

Pooled ETA_CL R²:

```text
0.3940
```

Selected exactly:

```text
WT
CRCL
SMOKING_HISTORY
LIVER_METS
```

`ETA_VC` remained negative with no selected features.

This confirmed V2.2 as the main-effect baseline.

---

## 12.2 High IIV

Approximate ETA_CL R²:

```text
-0.135
```

Selected:

```text
None
```

The target-level rule appropriately prevented false feature claims.

---

## 12.3 Linearly dependent

Approximate ETA_CL R²:

```text
0.397
```

Selected a valid identifiable representation:

```text
WT
CRCL
LIVER_METS
DEPENDENT_GROUP
```

This passed group-aware scoring.

---

## 12.4 Low frequency

Approximate ETA_CL R²:

```text
0.214
```

Selected:

```text
WT
CRCL
```

The true rare categorical effects were missed:

```text
SMOKING_HISTORY
LIVER_METS
```

No false final features were selected.

---

## 12.5 Nonlinear XOR

Approximate ETA_CL R²:

```text
0.167
```

The main-effect method did not recover the true interaction structure.

WT was retained, but CRCL and the XOR pair were not reliably recovered, and `TARGET_LESION_SUM` appeared as a false proxy.

This confirmed that a pure main-effect SGNN was insufficient for interaction-only structure.

---

## 12.6 Reduced N=50

Approximate ETA_CL R²:

```text
0.136
```

Selected:

```text
WT
CRCL
LIVER_METS
ALB
```

The model:

- missed `SMOKING_HISTORY`;
- selected `ALB` falsely.

This result became central to later subject-composition stability development.

---

# 13. Development beyond V2.2

V2.2 was deliberately frozen as the main-effect baseline.

Subsequent versions were designed to solve specific limitations rather than continuously retuning the same model.

---

# 14. SGNN V2.3: explicit interactions

V2.3 added pairwise binary interactions.

The interaction representation was conceptually:

```text
x_j × x_k × g_j × g_k × q_jk
```

where:

- `g_j` and `g_k` are parent feature gates;
- `q_jk` is an interaction-specific gate.

A strong-hierarchy principle was used so that selected interactions retained their parent variables.

The binary interaction candidates were constructed from:

```text
SEX_MALE
PRIOR_IO
PRIOR_DOCETAXEL
SMOKING_HISTORY
LIVER_METS
NULL_BINARY_1
```

---

## 14.1 What V2.3 solved

In XOR, the true:

```text
SMOKING_HISTORY × LIVER_METS
```

interaction became the highest-ranked interaction and was strongly stable.

Prediction improved substantially relative to V2.2.

---

## 14.2 New V2.3 problem

The interaction model also selected several false interactions in the Reference cohort.

The interaction architecture therefore improved nonlinear sensitivity but reduced specificity.

V2.3 was retained as a proof of concept, not as the final method.

---

# 15. SGNN V2.3.1: held-out interaction ablation and conditional refit

V2.3.1 separated main-effect discovery from interaction discovery more clearly.

For each trained model:

1. full outer-test predictions were generated;
2. one interaction gate was ablated;
3. prediction was repeated;
4. the change in held-out squared error was calculated.

Conceptually:

```text
delta_SE =
SE_ablated - SE_full
```

A positive value means the interaction improved prediction.

Interaction acceptance required the original interaction-gate evidence plus:

```text
mean repeat delta MSE > 0

median repeat delta MSE > 0

positive repeat fraction ≥ 0.80
```

If an interaction survived, its structural components were forced open during a conditional V2.2-style main-effect refit.

---

## 15.1 V2.3.1 XOR result

The true Smoking × Liver interaction remained strongly supported.

The conditional refit restored:

```text
WT
CRCL
```

and hierarchy retained:

```text
SMOKING_HISTORY
LIVER_METS
```

However, false interactions such as:

```text
SEX_MALE × PRIOR_IO
```

also improved prediction in all or most held-out repeats.

This showed that **held-out repeated CV within the same subjects was not sufficient to eliminate cohort-specific false relationships**.

---

## 15.2 V2.3.1 Reduced N=50 result

V2.3.1 recovered all four true reference covariates, but also selected several false features.

Most importantly, false interactions could look extremely convincing under repeated CV despite being known to be absent from the simulation truth.

This motivated subject-level composition resampling.

---

# 16. SGNN V2.3.2: subject-composition stability

The key question changed from:

> Does this feature survive different train/test folds of the same cohort?

to:

> Does this feature survive when the actual composition of the cohort changes?

V2.3.2 therefore added a population-composition audit.

The developmental configuration used:

```text
20 subject resamples
80% of subjects per resample
sampling without replacement
fixed middle lambda = 0.05
fixed analysis design
```

A previously discovered candidate could survive only if it recurred in at least:

```text
70% of subject compositions
```

or:

```text
14 / 20 resamples
```

The V2.3.2 layer was explicitly **filter-only**.

It could reject a V2.3.1 discovery but could not invent a new one.

---

# 17. What V2.3.2 demonstrated

## 17.1 XOR

True interaction:

```text
SMOKING_HISTORY × LIVER_METS
14 / 20 = 70%
```

Retained.

False interaction:

```text
SEX_MALE × PRIOR_IO
1 / 20 = 5%
```

Rejected.

This was a major improvement in interaction specificity.

However, the unconditioned main-effect audit reduced CRCL stability:

```text
CRCL = 7 / 20 = 35%
```

so the final XOR support became overly conservative.

---

## 17.2 Reduced N=50

V2.3.2 eliminated the previous false-positive explosion.

Examples:

```text
ALB                 40%
TARGET_LESION_SUM   20%
SEX_MALE             0%
PRIOR_DOCETAXEL      0%
```

All failed the 70% robust criterion.

False interactions also fell to approximately 0%.

However, true effects were lost:

```text
WT          90%
LIVER_METS  95%
CRCL        30%
SMOKING      0%
```

This showed that a hard population-stability filter can become too conservative when resampling reduces an already small `N=50` cohort to approximately `N=40`.

---

# 18. Why V2.4 was needed

The V2.3.2 interaction audit worked well.

The remaining problem was the main-effect audit.

In XOR, the main-effect model was being evaluated without conditioning on the already validated nonlinear structure.

That is statistically inconsistent.

If a true interaction exists, the remaining main effects should be assessed **after that interaction is represented**.

V2.4 therefore retained the successful V2.3.2 interaction-stability layer and changed the main-effect stage.

---

# 19. Frozen SGNN V2.4

V2.4 combines the strongest components of the earlier versions.

## 19.1 Target-level guard

First ask whether the target contains reproducible predictive signal.

No stable target signal means:

```text
select no covariates
```

This protects negative-control targets and High-IIV situations.

---

## 19.2 Main-effect baseline

Use the frozen V2.2 predictor-learning and fixed-pruning framework.

---

## 19.3 Interaction discovery

Use the V2.3 interaction architecture.

---

## 19.4 Interaction predictive guard

Use V2.3.1 held-out interaction ablation.

---

## 19.5 Population-composition interaction stability

Use the frozen V2.3.2 subject-resampling filter.

A candidate interaction must survive the prespecified 70% population-composition rule.

---

## 19.6 Interaction-conditioned main-effect audit

If an interaction is validated, force the interaction structure open during the resampled main-effect audit.

Then re-evaluate remaining candidate covariates conditionally.

This was the key change that restored CRCL in XOR.

---

## 19.7 Robust / uncertain interpretation

V2.4 distinguishes between:

```text
ROBUST
UNCERTAIN
NOT SUPPORTED
```

rather than forcing every feature into a binary causal conclusion.

This distinction is particularly important for small or information-limited cohorts.

---

# 20. Frozen V2.4 validation results

---

## 20.1 Nonlinear XOR

V2.4 retained the validated:

```text
SMOKING_HISTORY × LIVER_METS
```

interaction.

The interaction-conditioned main-effect resampling then produced approximately:

```text
WT      20 / 20 = 100%
CRCL    14 / 20 = 70%
```

while false proxy variables dropped below robust support.

Final robust support:

```text
WT
CRCL
SMOKING_HISTORY
LIVER_METS
```

Therefore:

```text
TP = 4
FP = 0
FN = 0

Sensitivity = 100%
Precision   = 100%
```

This represents **exact recovery of the intended XOR support**.

V2.4 therefore solved the major V2.2 interaction limitation without retaining the false-interaction contamination observed in V2.3/V2.3.1.

---

## 20.2 Reduced N=50

Robust support:

```text
WT
LIVER_METS
```

No robust false positives were retained.

However:

```text
CRCL
SMOKING_HISTORY
```

were not sufficiently population-stable to be called robust.

V2.4 therefore treats the small-cohort result as an **identifiability and information limitation**, not as definitive evidence that the weaker true effects are absent.

The important observation is that, at this sample size, some false variables can be as stable or more stable than weak true variables.

For example, in the developmental audit:

```text
ALB  ≈ 40%
CRCL ≈ 30%
```

No single stability cutoff can separate those variables correctly.

The correct conclusion is therefore not to tune the threshold lower.

The correct conclusion is that the cohort does not contain enough information for reliable automated discrimination.

---

## 20.3 High IIV

The High-IIV candidate-stage pooled ETA_CL R² was only slightly positive in the final development chain, but the complete target rule was not satisfied because lambda-level predictive stability was insufficient.

The target was therefore classified as lacking stable predictive signal.

Across the V2.4 subject-composition audit, prediction was strongly unstable/negative.

Final result:

```text
ETA_CL robust covariates: None
ETA_VC robust covariates: None
```

This is considered an **appropriate abstention**.

The algorithm should not be rewarded for forcing feature selection when the target cannot be reproduced reliably.

---

## 20.4 Linearly dependent

V2.4 robust support:

```text
WT
CRCL
LIVER_METS
DEPENDENT_GROUP
```

The exact labels:

```text
SMOKING_HISTORY
LIVER_METS
DEPENDENT_GROUP
```

are not jointly identifiable because one variable is an exact linear combination of the other two.

The correct validation rule is therefore group-aware.

V2.4 recovered:

```text
WT
CRCL
+
two members of the rank-2 dependent group
```

with no extraneous robust features.

Therefore:

```text
GROUP_AWARE_PASS = TRUE
```

This is the correct scientific interpretation even though a naive causal TP/FP calculation would treat `DEPENDENT_GROUP` as a false positive.

---

## 20.5 Low-frequency categorical

V2.4 retained:

```text
WT
CRCL
```

as robust.

The true 5%-prevalence effects:

```text
SMOKING_HISTORY
LIVER_METS
```

were not recovered.

Final conventional metrics were therefore approximately:

```text
TP = 2
FP = 0
FN = 2

Sensitivity = 50%
Precision   = 100%
```

This is consistent with the earlier V1/V2.2 limitation.

The result should be reported as a **known sensitivity limitation for very rare categorical effects**, not tuned away after observing the oracle truth.

---

# 21. Negative-control ETA_VC behavior

One of the strongest results across the project was the behavior of `ETA_VC`.

No covariate effect was simulated for Vc.

Across the validation scenarios, ETA_VC prediction generally remained negative or non-reproducible, and the final target-level guard prevented covariate selection.

This validates the logic:

```text
TARGET SIGNAL
AND
FEATURE / INTERACTION EVIDENCE
```

rather than allowing feature rank alone to determine final selection.

A feature can appear highly ranked even when the target itself is not reproducibly predictable.

Such a feature should not be called a meaningful covariate discovery.

---

# 22. Comparative development summary

| Version | Main effects | Nonlinear interaction | False-interaction control | Population stability | Small-N interpretation |
|---|---|---|---|---|---|
| V1 | Good in Reference | Poor | Limited | Same-cohort CV only | Limited |
| V2.1 | Developmental | Poor | Limited | Same-cohort CV only | Limited |
| V2.2 | Strong | Poor | Good for main effects | Same-cohort CV only | Proxy risk remains |
| V2.3 | Contaminated by interaction competition | Strong | Poor | Same-cohort CV only | Poor specificity |
| V2.3.1 | Conditional main effects improved | Strong | Improved but insufficient | Same subjects across repeats | False interactions remain |
| V2.3.2 | Too conservative if unconditioned | Strong | Strong | Yes | Can lose weak true effects |
| **V2.4** | **Strong and interaction-conditioned** | **Strong** | **Strong** | **Yes** | **Robust / uncertain interpretation** |

---

# 23. Scenario comparison across major versions

The table below summarizes the central scientific conclusions rather than every intermediate diagnostic.

| Scenario | Original Oracle / V1 | V2.2 | Frozen V2.4 |
|---|---|---|---|
| Reference | Exact four-effect recovery | Exact four-effect recovery | Main-effect benchmark retained |
| High IIV | No stable CL selection | No stable CL selection | Appropriate target-level abstention |
| Linearly dependent | Group-aware recovery | Group-aware recovery | Group-aware recovery with stronger specificity |
| Low frequency | Rare effects not reliably recovered | WT + CRCL | WT + CRCL; rare-effect limitation retained |
| Nonlinear XOR | Interaction missed / proxy selections | Interaction missed | Exact intended support recovered |
| Reduced N=50 | Unstable support / proxy behavior | WT + CRCL + Liver + false ALB | High specificity; weak effects unresolved |
| ETA_VC | None | None | None |

---

# 24. What improved most from V1 to V2.4

## 24.1 Training comparability

V2.2 removed an important source of gate-score ambiguity by separating predictor learning from a fixed-duration pruning phase.

---

## 24.2 Null calibration

Within-run artificial-null comparison reduced dependence on arbitrary absolute gate magnitude.

---

## 24.3 Interaction sensitivity

V2.3 introduced a direct mechanism for learning pairwise binary interactions.

---

## 24.4 Interaction validation

V2.3.1 showed that a candidate interaction should improve held-out prediction when removed versus retained.

---

## 24.5 Population-composition stability

V2.3.2 showed that repeated CV using the same subjects is not sufficient to eliminate cohort-specific false discoveries.

Changing subject composition was essential.

---

## 24.6 Conditional interpretation

V2.4 recognized that main effects must be re-evaluated in the context of a validated interaction rather than in a misspecified main-effect-only model.

---

## 24.7 Honest uncertainty

V2.4 stopped forcing low-information settings into a binary selected/not-selected interpretation.

This is particularly important in pharmacometric datasets, where sample size and subgroup prevalence can be limited.

---

# 25. Final validation matrix

| Scenario | Primary V2.4 conclusion | Status |
|---|---|---|
| Reference N=100 | Four known main-effect covariates recoverable | PASS |
| High IIV | Correctly abstains when target signal is unstable | PASS |
| Linearly dependent | Identifiable signal subspace recovered | PASS |
| Low-frequency categorical | 5%-prevalence categorical effects missed | KNOWN LIMITATION |
| Nonlinear XOR | Exact nonlinear support recovered | PASS |
| Reduced N=50 | Robust effects identified; weaker effects unresolved | KNOWN LIMITATION |
| ETA_VC negative control | No final covariates | PASS |

---

# 26. Validated strengths

The frozen V2.4 workflow demonstrated several strengths.

### 26.1 Standard continuous and categorical main effects

Under normal information conditions, the reference main-effect structure is recoverable.

### 26.2 Nonlinear pairwise interaction detection

A balanced XOR-only binary relationship can be identified.

### 26.3 Protection against false interactions

Subject-composition stability removes interactions that appear reproducible under ordinary repeated CV but are not population-stable.

### 26.4 Collinearity-aware interpretation

The validation framework does not incorrectly demand unique causal labels when exact linear dependence makes those labels non-identifiable.

### 26.5 Negative-control protection

Target-level predictive screening prevents feature selection for a target lacking reproducible covariate signal.

### 26.6 Appropriate abstention under overwhelming IIV

The method can return no robust features rather than forcing a spurious model.

---

# 27. Known operating limitations

## 27.1 Rare categorical covariates

Effects with approximately 5% prevalence were not reliably recovered in the current validation design.

This limitation should be stated explicitly.

Potential remedies in future applications are not simply lower thresholds.

Instead, rare covariates may require:

- larger sample size;
- biological prior knowledge;
- direct targeted NLME testing;
- combining related clinical categories where scientifically justified;
- external evidence.

---

## 27.2 Small cohorts

At `N = 50`, weak true covariates and cohort-specific proxies can have overlapping stability profiles.

Subject resampling improves false-positive control but reduces the effective training population further.

A weak covariate that fails the robust threshold should therefore not automatically be interpreted as biologically absent.

---

## 27.3 Oracle validation is not EBE validation

The current report describes models trained on known true ETA targets.

Real applications may introduce:

- EBE shrinkage;
- ETA estimation error;
- sparse concentration sampling;
- structural model misspecification;
- residual unexplained variability;
- missing covariates;
- measurement error.

A separate EBE-level validation should therefore be considered before deployment.

---

## 27.4 SGNN selection is not final pharmacometric confirmation

A machine-learning candidate should still undergo conventional PopPK assessment.

Possible downstream steps include:

1. parameter-covariate relationship specification;
2. model fitting in nlmixr2 or another NLME platform;
3. objective-function or likelihood comparison;
4. parameter uncertainty evaluation;
5. goodness-of-fit plots;
6. visual predictive checks;
7. bootstrap analysis;
8. sensitivity analysis;
9. clinical and biological plausibility review.

---

# 28. Recommended interpretation of SGNN output

The SGNN should be viewed as a **candidate prioritization layer**.

A practical interpretation is:

### ROBUST

The relationship has:

- target-level predictive support;
- gate/rank stability;
- null-feature separation;
- lambda stability;
- and, where applicable, subject-composition stability.

These are the strongest candidates for downstream pharmacometric testing.

### UNCERTAIN

The relationship has some evidence but does not satisfy the full population-stability standard.

This category is particularly important when:

- N is small;
- prevalence is low;
- multiple correlated proxies compete;
- information is insufficient to distinguish causal structure.

These features may still deserve targeted NLME evaluation if supported scientifically.

### NOT SUPPORTED

The available SGNN evidence is weak, unstable, null-like, or occurs in a target without reproducible predictive signal.

---

# 29. Recommended frozen V2.4 workflow

A high-level implementation of the final pipeline is:

```text
Input:
covariates + ETA target
        |
        v
Target-level predictive guard
        |
        |-- no reproducible signal --> select nothing
        |
        v
Frozen V2.2 main-effect SGNN
        |
        v
V2.3 interaction discovery
        |
        v
V2.3.1 held-out interaction ablation
        |
        v
V2.3.2 subject-composition interaction audit
        |
        v
Validated interaction(s)?
        |
        |-- YES --> force interaction structure open
        |           and run conditional main-effect
        |           population stability audit
        |
        |-- NO  --> run standard main-effect
                    population stability audit
        |
        v
Classify:
ROBUST / UNCERTAIN / NOT SUPPORTED
        |
        v
Downstream PopPK/NLME confirmation
```

---

# 30. Why V2.4 should remain frozen

The V2.4 design was developed using the Reference, XOR, and Reduced-N50 behavior.

After the method was frozen, the remaining High-IIV, Linearly-Dependent, and Low-Frequency scenarios were evaluated without changing the core thresholds or architecture.

This separation is important.

Continuing to modify thresholds until every known oracle effect is recovered would convert the validation suite into a tuning set and make later performance claims much less meaningful.

The two remaining weaknesses are therefore retained as documented operating limitations rather than targets for post-hoc threshold adjustment.

---

# 31. Final conclusion

The oracle SGNN project progressed from a useful but limited stochastic-gate neural network into a more structured covariate-screening framework.

The original SGNN established that stochastic gates could recover known PopPK covariates under favorable conditions.

V2.2 improved training comparability and became a strong main-effect baseline.

The interaction-development sequence then demonstrated several important principles:

- nonlinear relationships require explicit representation;
- improved prediction does not guarantee correct covariate identification;
- repeated cross-validation does not guarantee population stability;
- subject-composition resampling can expose apparently convincing false relationships;
- main effects should be interpreted conditionally when a validated interaction exists;
- and low-information datasets should be allowed to remain uncertain.

The final frozen V2.4 workflow therefore emphasizes:

```text
prediction
+
feature stability
+
null calibration
+
interaction validation
+
subject-composition stability
+
identifiability-aware interpretation
```

rather than relying on a single gate magnitude, predictive R², or selected feature list.

The final method performed well across the majority of controlled oracle stress tests while clearly identifying two boundaries of use:

```text
rare categorical effects
small / information-limited cohorts
```

These limitations are scientifically plausible and should remain visible in downstream use.

**SGNN V2.4 should therefore be used as an interpretable, stability-aware covariate-screening tool that supports—but does not replace—formal population-PK model development and confirmation.**

---

# 32. Key project artifacts

Representative source and validation files include:

```text
Cohort_Covariate_Oral_SGNN_Validation/
├── README.md
├── 00_Create_Validation_Cohorts.Rmd
├── Reference/
├── High_IIV/
├── Linearly_Dependent/
├── Low_Frequency_Categorical/
├── Nonlinear_XOR/
├── Reduced_N50/
├── SGNN_V2.2_Validation/
├── SGNN_V2.3_Validation/
├── SGNN_V2.3.1_Validation/
├── SGNN_V2.3.2_Validation/
├── SGNN_V2.4_Validation/
└── SGNN_V2.4_Frozen_Validation/
```

Important scenario-construction files include:

```text
02_Create_High_IIV_Oracle_Cohort.R
04_Create_Linearly_Dependent_Oracle_Cohort.R
06_Create_Low_Frequency_Categorical_Oracle_Cohort.R
08_Create_Nonlinear_XOR_Oracle_Cohort.R
10_Create_Reduced_N50_Oracle_Cohort.R
```

Important validation notebooks and cores developed during the project include the original oracle notebooks, the frozen V2.2 SGNN core, the V2.3 interaction implementation, V2.3.1 interaction-ablation logic, V2.3.2 population-stability audit, and frozen V2.4 validation notebooks.

---

# 33. Suggested next steps

The oracle-method development is complete enough to freeze V2.4.

Recommended next work:

1. **Archive the frozen V2.4 code and validation outputs.**
2. **Add this report to the project repository.**
3. **Create an EBE validation workflow** using ETAs estimated from a covariate-free nlmixr2 base model.
4. Compare oracle versus EBE covariate recovery.
5. Quantify the effect of EBE shrinkage on SGNN feature stability.
6. Integrate SGNN candidates with the broader XGBoost/SHAP and pharmacometric workflow.
7. Use the ML methods as candidate generators rather than final model-building authorities.
8. Confirm selected covariates in the final NLME model.

---

## Final status

```text
SGNN V2.4
STATUS: FROZEN

Validated strengths:
- standard main effects
- nonlinear binary interaction
- linear-dependence / identifiability handling
- false-interaction control
- target-level negative-control protection
- appropriate High-IIV abstention

Known limitations:
- very low-prevalence categorical effects
- weak effects in small cohorts

Intended role:
stability-aware PopPK covariate screening and prioritization
```
