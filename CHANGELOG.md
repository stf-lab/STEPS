# Changelog

Changes made in this fork compared with the WHO NCD Surveillance STEPS
toolkit it was copied from. The newest changes come first.

**Keeping this file up to date:** when you change something people will
notice (a setting, a file location, a new step, a fix), add a line under the
newest date heading, or add a new heading with today's date. Write what
changed and what users need to do about it, not how the code works. Commit
this file together with the change itself.

## 10–11 December 2026 (branch `STEPS-AI-model-change`)

### One folder per survey
- Each survey now has its own folder, `STEPS_data_analysis/surveys/<survey folder>/`
  (for example `surveys/Country-2026/`). It holds:
  - `survey_config.R`: all the survey's settings (country, ISO code, survey
    years, language, stratifiers, minimum denominator, LLM choice).
  - `data_input/`: the survey's input files.
  - `outputs/` and `temp/`: created by the scripts.
- The scripts no longer contain any survey-specific settings, so they don't
  need editing for each new survey. To start a survey, copy
  `surveys/EXAMPLE`, rename the copy and edit its `survey_config.R`.
- `0_main script.R` asks which survey folder to analyse (or set
  `survey_folder` at the top). It checks the settings first and stops with a
  list of anything that needs fixing.
- `input_dir` and `output_dir` in `survey_config.R` can point to other
  folders (e.g. `D:/STEPS-data/Country-2026/data`). By default they are
  `data_input/` and `outputs/` in the survey folder. Input files are found
  by their names: `<ISO>_data.xlsx`, `<ISO>_xls_form.xlsx`,
  `<ISO>_input_matrix.xlsx` and, for steps 6 to 8,
  `<ISO>_data_for_comparison.xlsx`.
- Survey folders are not uploaded to GitHub (they are in `.gitignore`), so
  survey data and results stay on your computer. Back them up yourself.
  The one exception is `surveys/EXAMPLE`, which stays in the repository
  (but not its `outputs/` and `temp/`).
- The input files that used to be in `STEPS_data_analysis/data_input/` moved
  to `surveys/EXAMPLE/data_input/`.

### Example survey
- `surveys/EXAMPLE` uses a small synthetic dataset (600 rows) drawn from the
  WHO demo data. It includes the `wstep3lab` weight the demo indicator
  matrix needs, so every step runs on it. The original larger demo data is
  still in the git history.
- EXAMPLE has `use_llm = FALSE`, so it runs without an API key.

### Report drafting with an LLM (steps 4 and 7)
- Choose the provider in `survey_config.R` with `llm_provider`: `"groq"`
  (default), `"openai"`, `"claude"`, `"gemini"` or `"openrouter"`.
  `llm_model = ""` uses that provider's default model, which is printed when
  the script runs. You can also name a model yourself.
- `use_llm = FALSE` writes placeholder text instead of calling an LLM, so
  the whole pipeline runs without a key.
- API keys are kept only in the `.Renviron` file in the project folder,
  never in a script or in `survey_config.R`. The main script creates this
  file on its first run, with one empty line per provider. `.Renviron` is
  not uploaded to GitHub.
- Safer calls: a limited number of retries, a timeout on each request, and
  clear error messages for a missing key, a wrong model or a refused
  request, instead of retrying forever.
- The unused `openai` R package is no longer needed.

### Outputs
- Step 5 writes `data_fromR.xlsx` into the survey's output folder. It used
  to overwrite `templates/data_fromR.xlsx`, which changed a file tracked by
  git on every run.

### Smoke test and automatic check on GitHub
- `STEPS_data_analysis/tests/smoke/run_smoke_test.R` runs the main script on
  the EXAMPLE survey with the LLM switched off, and checks that every step
  (1a to 8) creates its output. Run it from RStudio (open the file and press
  Source) after changing the scripts.
- GitHub runs the same test automatically on every push (Actions tab,
  "Smoke test").

### Other
- Added `README.md` with setup steps, the folder layout, what each step does
  and the settings.
- Removed `1_data_processing_script.R`, an old script the main script no
  longer ran (step 1b does this work).
- `0_main script.R` no longer loads the unused packages `ggimage`,
  `polyglotr` and `docxtractr`. It also switches R to UTF-8 so text like
  "18–69" in tables comes out correctly, and it can be run from a terminal
  with Rscript.
