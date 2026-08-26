AI Evidence Figure Export
=========================

Each PNG contains three vertically stacked evidence panels:

1. XGBoost source-covariate importance
2. XGBoost + SHAP mean absolute SHAP evidence
3. SGNN V3 retrospective 0.60 MAIN-effect sensitivity view

Scenarios:
- Reference
- High IIV
- Linear Dependence
- Low Frequency
- Nonlinear XOR
- Reduced N=50

Targets:
- ETA_CL
- ETA_VC

IMPORTANT SCIENTIFIC NOTE
-------------------------
The SGNN 0.60 view is retrospective/developmental.

No SGNN models were retrained to produce this view.
The saved population selection frequencies were retained.

The 0.60 decision boundary is applied only to eligible ordinary
MAIN effects while preserving:
- the target predictive-signal guard,
- V2.3.1 candidate status,
- validated interaction-parent support,
- frozen interaction classifications.

The frozen SGNN V3.0.1 production population threshold remains 0.70.

XGBoost and SHAP are not independent ML models.
SHAP explains the fitted XGBoost model and is displayed separately
to show the magnitude and form of tree-model feature evidence.

ADDITIONAL SUMMARY FIGURES
==========================

ml_covariate_selection_accuracy_precision.png
    Existing summary figure copied from ai_validation_summary.

ml_covariate_selection_precision_vs_sensitivity.png
    Six-scenario macro-average precision versus sensitivity for:
      - XGBoost Top 5
      - XGBoost + SHAP
      - SGNN retrospective 0.60 MAIN-effect sensitivity view

ml_covariate_selection_false_positive_burden.png
    Aggregate false-positive selections across the six validation scenarios:
      - XGBoost Top 5: 12
      - XGBoost + SHAP: 8
      - SGNN 0.60: 1

sgnn_reference_nlme_delta_objf.png
    Formal nlmixr2/FOCEI confirmation of the four developmental
    SGNN-prioritized Reference covariates tested individually on CL.

    Delta OBJF is defined as:
        OBJF(M0) - OBJF(candidate)

    Therefore positive Delta OBJF indicates improvement.

    Results:
      CRCL              +11.81
      LIVER_METS        +22.35
      WT                +13.01
      SMOKING_HISTORY    +5.75

SCIENTIFIC CAUTION
------------------
SGNN 0.60 is a retrospective/developmental sensitivity analysis.
The frozen V3.0.1 production population-stability threshold remains 0.70.
Independent confirmation is required before prospective adoption of 0.60.
