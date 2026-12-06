# Design sensitivity checks

`design_sensitivity.R` re-fits the main ST02 and ST03 models under alternative survey-design choices:

1. **Domain estimation (ST02, ST03).** The design is built on the full respondent file and restricted with `survey::subset()`, instead of being built on pre-filtered data.
2. **Subsample weight (ST02).** The disability items come from long-questionnaire households only, so the models are also fitted with the subsample household weight `hv028` alongside `hv005`.
3. **Pooled weights (ST03).** Women's weights are scaled by the same per-stratum subsample factor as men's, because both the NCD items and the men's interview come from long-questionnaire households.

Run both study workflows first, then run this from the repository root:

```bash
Rscript _CHECKS/design_sensitivity.R
```

Results are written to `_CHECKS/output/` (not versioned). They contain only aggregate estimates.
