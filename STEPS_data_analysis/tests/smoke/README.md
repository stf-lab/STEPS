# Smoke test

Runs the whole pipeline (scripts 1a to 8) on a small synthetic dataset and
checks that every step finishes and writes its outputs. The LLM calls in
scripts 4 and 7 are replaced by a stub that returns placeholder text, so no
API key or internet access is needed. GitHub Actions runs it on every push
(`.github/workflows/smoke-test.yml`); it takes about 6 minutes.

Run it yourself from the repository root:

```
Rscript STEPS_data_analysis/tests/smoke/run_smoke_test.R
```

The pipeline runs in a temporary copy of the project, so your `outputs/` and
`data_input/` folders are not touched. Useful options:

- `--only=3,4` runs only those steps (plus 1a and 1b, which every step needs).
- `--keep` keeps the temporary folder so you can open the outputs; on a
  failure it also saves the workspace there for debugging.
- `--data-dir=STEPS_data_analysis/data_input` runs on your own inputs
  instead of the synthetic ones.

## The synthetic data

`fixtures/` holds the four input files, made by `make_synthetic_data.R` from
the demo inputs in `data_input/`: 600 rows drawn at random (balanced by sex
and age group), with new ids, PSUs and strata and jittered measurements. The
indicator matrix and XLS form are copied unchanged. Re-run that script only
if the demo inputs change shape.

The settings in `run_smoke_test.R` mirror `0_main script.R`. If you add a
setting there that the step scripts read, add it to the smoke test too.
