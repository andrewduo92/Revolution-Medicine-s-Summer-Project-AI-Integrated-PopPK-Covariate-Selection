# Stage 05 — ETA / Shrinkage

**Project:** classic_validation_linear_dependence
**Dataset:** poppk_dataset_clinical.csv
**Selected Stage 02 model:** FOCEi__proportional__CL_Vc

## Purpose

This stage extracts subject-level empirical Bayes ETA estimates from the selected Stage 02 nlmixr2 fit, assesses ETA shrinkage, and constructs the subject-level dataset used for AI covariate discovery.

## ETA targets

ETA_CL, ETA_VC

## Shrinkage

Project caution threshold: 20%
Project review threshold: 30%

## AI Handoff

Overall status: READY FOR AI
AI dataset: Exports/stage05_subject_level_ai_dataset.csv
