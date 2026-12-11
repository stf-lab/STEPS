# Smoke test

Runs the whole pipeline (scripts 1a to 8) on a small synthetic dataset and
checks that every step finishes and writes its outputs. The LLM calls in
scripts 4 and 7 are replaced by a stub that returns placeholder text, so no
API key or internet access is needed. GitHub Actions runs it on every push
(`.github/workflows/smoke-test.yml`); it takes about 6 minutes.

Run it from RStudio by opening `run_smoke_test.R` and pressing Source, or
from the R console:

```
source("STEPS_data_analysis/tests/smoke/run_smoke_test.R")
```

or from a terminal at the repository root:

```
Rscript STEPS_data_analysis/tests/smoke/run_smoke_test.R
```

Either way the pipeline runs in a fresh R process, so it starts from a clean
session and leaves the variables in your own session alone.

The pipeline runs in a temporary copy of the project, so your `surveys/`
folders are not touched. Useful options (from the console, set
them first, e.g. `smoke_test_args = c("--only=3,4", "--keep")`, then source):

- `--only=3,4` runs only those steps (plus 1a and 1b, which every step needs).
- `--keep` keeps the temporary folder so you can open the outputs; on a
  failure it also saves the workspace there for debugging.
- `--data-dir=STEPS_data_analysis/surveys/EXAMPLE/data_input` runs on other
  inputs (four files named `ISO_*.xlsx`) instead of the synthetic ones.

## The synthetic data

`fixtures/` holds the four input files, made by `make_synthetic_data.R` from
the demo inputs in `surveys/EXAMPLE/data_input/`: 600 rows drawn at random (balanced by sex
and age group), with new ids, PSUs and strata and jittered measurements. The
indicator matrix and XLS form are copied unchanged. Re-run that script only
if the demo inputs change shape.

`run_smoke_test.R` only starts the run; the steps themselves are in
`smoke_pipeline.R`. Its survey settings are in `survey_config.R` here, read
by the same loader as `0_main script.R` (`scripts/functions/load_survey_config.R`).
If you add a setting to the survey config, add it here too.
