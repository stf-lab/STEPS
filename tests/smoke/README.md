# Smoke test

Runs `scripts/0_main script.R` on the EXAMPLE survey (`SURVEYS/EXAMPLE`) and
checks that every step, 1a to 8, finishes and writes its output. The LLM is
switched off for the run, so scripts 5 and 7 write placeholder text and no API
key or internet access is needed. GitHub Actions runs it on every push
(`.github/workflows/smoke-test.yml`, on Ubuntu). Ubuntu has no Excel or
Word, so there step 4 skips the A4 infographic pages; run the test on
Windows to check those too.

Run it from RStudio by opening `run_smoke_test.R` and pressing Source, or
from the R console:

```
source("tests/smoke/run_smoke_test.R")
```

or from a terminal at the repository root:

```
Rscript tests/smoke/run_smoke_test.R
```

The main script runs in a fresh R process, so your own R session and its
variables are left alone. Outputs go to `SURVEYS/EXAMPLE/outputs/`, which git
ignores.

To check one of your own surveys the same way, add `--survey=Country-2026`
(from the console: `smoke_test_args = "--survey=Country-2026"`, then source).

## The EXAMPLE data

The EXAMPLE data files are a small synthetic sample (600 rows) drawn from
the WHO demo dataset, with new ids, PSUs and strata, jittered measurements,
and the `wstep3lab` weight the demo matrix needs. The indicator matrix and
XLS form are the WHO demo files, unchanged. The original, larger demo data
is still in the git history (commit 580c760, `STEPS_data_analysis/data_input/`).
