# R Shiny integration

Treat SGNN V3 as a background Python job from Shiny. Do not run the full SGNN inside a reactive expression.

Recommended command shape:

```text
/opt/python/3.12/bin/python /path/to/SGNN_V3_Integrated/sgnn_v3.py \
  --config /path/to/project/config/project.yml \
  --output /path/to/project/results/04_SGNN/Tables \
  --run-mode full
```

The Shiny layer should consume:

```text
sgnn_v3_consensus_evidence.csv
sgnn_v3_final_evidence.csv
sgnn_v3_run_manifest.json
```

For Stage 05 consensus, count SGNN support only when:

```text
EVIDENCE_CLASS == ROBUST
```

Keep `UNCERTAIN` visible to the scientist but do not give it the full SGNN support weight.
