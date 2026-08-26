# v0.5 Integration Notes

## Integration objective

Unify the existing v0.4.1 cohort/data inspection experience with the validated classical PopPK and AI-assisted result trees without changing validated scientific algorithms.

## Included in this build

- Four-workspace navigation:
  1. Project / Cohort
  2. Classical PopPK
  3. AI Integration
  4. Comparison / Reporting
- Existing v0.4.1 cohort and population inspection workflow retained.
- Six frozen methodological validation scenarios retained read-only.
- Classical workflow result-tree detection.
- Explicit `02 IIV / RUV / FOCEI` status row.
- Classical bootstrap target selector: 100 / 200 / 500 / 1000.
- Classical NPDE shown as `PLANNED` until implementation and validation are complete.
- Existing AI project detection from `RShiny_AI_Integration_Starter/projects/`.
- AI01 through AI09 status display.
- Consensus CSV viewer.
- AI07 CSV/result-manifest viewer.
- AI08 table and figure viewer.
- AI09 table and figure viewer.
- AI09 final-decision reader.
- Qualification parity plan replacing a permanent "limitations" framing for future app development.
- Integration settings persisted in `config/integration_settings.yml`; copied into the current app project config directory when a v0.5 project has been saved.

## Deliberately not implemented in this build

- Classical NPDE computation.
- New classical model fitting logic.
- New AI algorithm logic.
- Automatic execution of AI06-AI09.
- Automatic execution of all classical stages.
- Automatic scientist acceptance of the final model.

These require wiring to known validated backend entrypoints rather than inventing new behavior inside Shiny.

## Historical-result rule

Existing AI09 results remain historical source-of-truth outputs. If that run used classical bootstrap N=100, AI bootstrap N=500, and had no classical NPDE, v0.5 does not rewrite those facts.

For future runs, the app design supports:

- configurable bootstrap target;
- actual completed replicate count recorded per run;
- symmetric NPDE display after classical NPDE is validated.

## Runtime QA note

The build environment used to assemble this archive did not contain `Rscript`, so a live Shiny launch could not be performed here. Static delimiter/source checks passed. The next QA step should be launching the app in the user's Posit environment, where R/Shiny and the sibling validated result folders are available.
