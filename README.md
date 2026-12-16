# STEPS data analysis

R scripts that turn a WHO STEPS survey dataset (the WHO STEPwise approach to
noncommunicable disease risk-factor surveillance) into report-ready outputs:
a data book, a fact sheet, a draft narrative report, infographic data and,
when an earlier survey round is available, a comparative analysis and a
comparative fact sheet. Outputs are Word and Excel files built from the
templates in `templates/`.

This repository is a fork of the WHO NCD Surveillance STEPS toolkit. The
full user guide is in
[`STEPS data analysis - User Guide_Aug_2026.pdf`](STEPS%20data%20analysis%20-%20User%20Guide_Aug_2026.pdf).

## Repository layout

```
STEPS.Rproj                     RStudio project file: double-click to start
run_analysis.R                  Runs the main script (alternative to opening scripts/)
.Rprofile                       Opens the main script when STEPS.Rproj is opened
SURVEYS/                        One folder per survey (only EXAMPLE is in git)
  EXAMPLE/
    data_input/                 The survey's input files (small synthetic demo data)
      survey_config.R           The survey's settings: country, ISO code, years ...
    outputs/                    Created on first run: final outputs only (data book, fact sheet,
                                report, infographic workbook, all infographics in one PDF)
                                plus charts/
    temp/                       Created on first run: intermediate files (emptied each run)
scripts/
  0_main script.R               Entry point: picks a survey, then runs steps 1 to 8
  1a ... 8_*.R                  Pipeline steps (see below)
  functions/                    Shared helpers, table formatting, CVD risk reference data
templates/                      Word and Excel templates used for the outputs
API comparisons ppt/            Slides comparing LLM API options
```

The scripts hold no survey-specific settings. Each survey's settings, input
files and outputs live together in its own folder under
`SURVEYS/`: final outputs go to `SURVEYS/<survey>/outputs/` and every
intermediate file (databook parts, report section files, the figure list,
single infographic pages as PDF and EMF, comparison chart pictures) to `SURVEYS/<survey>/temp/`,
which step 1b empties at the start of each run.

Survey folders are listed in `.gitignore`, so your survey data and results
are never uploaded to GitHub. The one exception is `SURVEYS/EXAMPLE/`, the
demo survey, which stays in the repository as a template (its `outputs/` and
`temp/` are still ignored). Because git does not keep your own survey
folders, back them up yourself (for example to OneDrive).

## Setup

1. Install R (4.x) and, ideally, RStudio. The main script uses `rstudioapi`
   to find its own folder when it is run from RStudio.
2. Install the packages the main script loads:

   ```r
   install.packages(c(
     "ggplot2", "ggtext", "dplyr", "tidyr", "ggimage", "ggpubr", "cowplot",
     "officer", "flextable", "readxl", "writexl", "purrr", "stringr", "httr",
     "jsonlite", "openxlsx", "tidyverse", "survey", "haven",
     "polyglotr", "magrittr", "knitr", "docxtractr", "future.apply", "future",
     "patchwork", "rstudioapi", "devEMF", "pdftools", "magick"
   ))
   ```

3. Create a folder for your survey: copy `SURVEYS/EXAMPLE`
   and rename the copy, for example `SURVEYS/Country-2026`.

4. Put the survey's files in its `data_input/` folder, replacing `ISO` in each file name with the
   `country_iso` code from `survey_config.R`. The scripts find the files by
   these names; if a required one is missing, the main script stops at the
   start and lists it:

   | File | Used by | Contents |
   |---|---|---|
   | `ISO_data.xlsx` | 1b | Current survey dataset |
   | `ISO_xls_form.xlsx` | 1b | XLSForm questionnaire (labels and choices) |
   | `ISO_input_matrix.xlsx` | 1a onwards | Indicator matrix (`indicators` sheet) |
   | `data_for_comparison.xlsx` | 6 | Previous survey round (optional). Steps 6 to 8 run only when this file is there; its name is set in `data_for_comparison` |

5. Edit the survey's `data_input/survey_config.R` in RStudio (a
   `survey_config.R` directly in the survey folder, as in older survey
   folders, is also found). It is a short R file that only sets values, and
   each setting is explained in it:

   | Setting | Meaning |
   |---|---|
   | `country_iso` | 3-letter ISO code; must match the input file names |
   | `cvd_iso` | Country used for the CVD risk charts; leave `""` to use `country_iso` |
   | `country`, `survey_year`, `previous_survey_year` | Used in titles and the comparative analysis (`previous_survey_year` = year of the comparison data) |
   | `data_for_comparison` | File name of the previous survey's data in `data_input/` (default `"data_for_comparison.xlsx"`). Without that file, steps 6 to 8 are skipped |
   | `language` | Output language: english, french, arabic, spanish, russian or other |
   | `demographics_section_header` | Name of the demographics section, as written in the matrix |
   | `column_stratifier`, `row_stratifiers`, `row_stratifier_titles` | Table stratifiers (default: sex by age group) |
   | `report_significance` | `"Yes"` or `"No"`: whether to report significance in comparisons |
   | `min_denominator` | Minimum unweighted denominator for an estimate (default 100) |
   | `report_title` | Title on the report's cover page; `""` = "STEPS Survey"; the country and year are printed under the title |
   | `vars_exempt_77_88` | Variables where 77 and 88 are real values, not missing codes |
   | `use_llm` | `TRUE` to draft report text with an LLM (needs an API key); `FALSE` writes placeholder text, so everything runs without a key. EXAMPLE has `FALSE`. |
   | `llm_provider`, `llm_model` | Which LLM drafts the text in steps 5 and 7: `"groq"` (default), `"openai"`, `"claude"`, `"gemini"` or `"openrouter"`, and which model (`""` = the provider's default; see step 6) |
   | `llm_max_retries` | How often to retry after rate limits or server errors (default 5) |

   If a setting is missing or wrong, the main script stops at the start and
   lists what to fix.

6. Only for the LLM-drafted narrative in steps 5 and 7 (`use_llm = TRUE`):
   choose the provider and model in your survey's `survey_config.R`. One
   example per provider (pick one pair):

   ```r
   llm_provider = "groq";       llm_model = "openai/gpt-oss-120b"
   llm_provider = "openai";     llm_model = "gpt-6.2-sol"
   llm_provider = "claude";     llm_model = "claude-opus-5-5"
   llm_provider = "gemini";     llm_model = "gemini-4-hydrogen"
   llm_provider = "openrouter"; llm_model = "anthropic/claude-sonnet-5-5"
   ```

   With `llm_model = ""` each provider uses its default: the models above,
   except OpenRouter, whose default is `openai/gpt-oss-120b` (all current in
   December 2026). The script prints the provider and model it uses.
   [OpenRouter](https://openrouter.ai/models) is one account and one key for
   models from many companies: set `llm_model` to any model name from its
   list. Providers retire models over time; if a call fails because the
   model is not found, pick a current one from
   [Groq](https://console.groq.com/docs/models),
   [OpenAI](https://developers.openai.com/api/docs/models),
   [Claude](https://platform.claude.com/docs/en/about-claude/models/overview),
   [Gemini](https://ai.google.dev/gemini-api/docs/models) or
   [OpenRouter](https://openrouter.ai/models).

   Then put your API key in the file `.Renviron` in the project folder (next
   to `STEPS.Rproj`). `.Renviron` is a plain text file that R reads when it
   starts, to set values such as passwords and keys outside your scripts.
   The main script creates it the first time it runs, as a copy of
   `.Renviron.example` (kept in the repository), with one empty line:

   ```
   LLM_API_KEY=
   ```

   Open it in RStudio (Files pane; turn on **Show Hidden Files** if you don't
   see it), paste the key of the provider set in `survey_config.R` after the
   `=`, save, and restart R (**Session > Restart R**). When you switch
   provider, replace the key. `LLM_API_KEY` is the only key setting. Get keys at
   [Groq](https://console.groq.com/keys),
   [OpenAI](https://platform.openai.com/api-keys),
   [Claude](https://platform.claude.com/settings/keys),
   [Gemini](https://aistudio.google.com/apikey) or
   [OpenRouter](https://openrouter.ai/settings/keys).
   Git ignores `.Renviron`, so your keys are never uploaded. Never put a key
   in a script or in `survey_config.R`.

## Running the analysis

Double-click `STEPS.Rproj`. RStudio opens with `scripts/0_main script.R`
already in the editor; click **Source** to run it from top to bottom (or
open `run_analysis.R` in the top folder and click **Source** there, which
does the same). It asks which survey
folder to analyse (to skip the question, write the folder name in
`survey_folder = ""` near the top), reads that survey's `survey_config.R`,
loads the packages and then sources each step in order:

| Step | Script | What it does | Needs |
|---|---|---|---|
| 1a | `1a_matrix_validation.R` | Loads the indicator matrix and checks it for errors | required |
| 1b | `1b_data_processing_script.R` | Cleans the survey data, applies labels, checks weights, builds the analysis dataset | required |
| 2 | `2_databook_generation.R` | Data book (Word) with a table per indicator | 1a, 1b |
| 3 | `3_factsheet_generation.R` | Fact sheet (Word) | 1a, 1b |
| 3b | `3b_report_charts.R` | Numbered charts (Figure 1, 2, ...) of the key fact sheet indicators, as EMF and PNG, in `outputs/charts/` | 1a, 1b |
| 4 | `4_generating_data_for_infographics.R` | Excel data for the infographics, and all infographics as full A4 pages in one PDF, `outputs/<ISO>-<year>_infographics_<date>_<time>.pdf` (needs Excel on Windows) | 1a, 1b |
| 5 | `5_generating_numbers_plus_narrative.R` | Report numbers plus a draft narrative per section (uses the LLM), with the charts placed under the text that cites them and an infographic page at the start of each section; the report opens with a green cover, table of contents, Foreword, Acknowledgements, an LLM executive summary and chapters 1-3 (lists at the top of the script) | 1a, 1b, API key; uses 3b and 4 |
| 6 | `6_comparative_data_and_matrix_processing.R` | Processes the previous survey and builds comparison matrices | 1a, 1b, comparison data |
| 7 | `7_comparative_analysis.R` | Comparative report sections (uses the LLM) | 6, API key |
| 8 | `8_comparative_factsheet.R` | Comparative fact sheet (Word) | 6 |

Steps 1a and 1b must always run first. Steps 2, 3, 3b and 4 are independent
of each other; step 5 runs after 3b and 4 because it puts their charts and
infographic pages into the report (it runs 3b itself if needed), as are 7 and 8 once 6 has run. To produce only some outputs, comment out
the `source(...)` lines you don't need in the main script. Steps 6 to 8 run
only when the previous survey's data is in `data_input/` (see
`data_for_comparison`); without it the main script prints a message and skips
them. Without an API key, set `use_llm = FALSE` in `survey_config.R` and
steps 5 and 7 write placeholder text.

Output file names start with `<ISO>-<survey_year>`. Most Word outputs also
carry a timestamp, so earlier runs are kept; comparative report sections go to
`SURVEYS/<survey>/outputs/comparative/`. The infographic data
(`data_infographics.xlsx`) is written to the survey's `temp/` folder, so the files in
`templates/` are never changed by a run.

### Charts and infographics in the report

- **Charts (step 3b).** Charts of the key fact sheet indicators (the rows of
  the input matrix that have a `factsheet_desc`), numbered in report order:
  `outputs/charts/emf/fig01_currently_smoke_tobacco.emf` and so on, with the
  same charts as PNG (300 dpi) in `outputs/charts/png/` for slides or e-mail. A single
  prevalence gets doughnuts for both sexes, men and women (95% CI under
  each) and bars with 95% CI by age group; an indicator with categories
  (BMI classes, smoking status) gets a segmented doughnut; diagnosed / on
  treatment / controlled among people with a condition becomes one care
  cascade. `overview_selected_risk_factors.emf` (not numbered, not in the
  report) shows all of them for both sexes. Charts are EMF (vector, transparent
  background): they go into the Word report as they are, stay sharp when
  printed, and can be ungrouped and edited in Word or PowerPoint.
  `temp/figure_list.csv` lists each figure's number, title and values.
- **The AI cites the figures.** Step 5 gives the LLM the list of figures for
  each part of the report (number, title, values) and asks it to refer to
  them as "Figure N". Each figure is placed under that text with the caption
  "Figure N. Title".
- **Infographic pages (step 4).** After filling `temp/data_infographics.xlsx`, step 4
  asks Excel to print each sheet of the infographic workbook (Tobacco,
  Alcohol Use, Diet ...) to one A4 page with no margins
  (`temp/infographics_pdf/NN_<sheet>.pdf`), joins all pages into one PDF
  (`outputs/<ISO>-<year>_infographics_<date>_<time>.pdf`, saved by Word, vector, full A4
  pages exactly as in the report) and copies
  each page as a vector picture (`temp/emf/NN_<sheet>.emf`), so the page stays
  sharp in Word and uses the fonts installed on the computer; if Excel cannot
  make the EMF, a picture (PNG) of the page is used. Step 5 then starts the
  matching report section with that page, as a separate full A4 page without
  page number. This needs Microsoft Excel on Windows; without it the report
  is made without infographic pages. To change an infographic's design, edit
  `templates/infographic charts.xlsx`. Which sheet goes with which section is
  set in `infographic_sections` in step 4.

### Highlights in the report: yellow and green

- **Yellow = text that needs a person**: placeholders such as
  `[insert country name]`, notes where the LLM writes about itself or
  missing data, subsections without results. The console lists them at the end
  of step 5.
- **Green = a number not confirmed against the R results.** Step 5 checks
  every number in the AI text (background, survey measures, findings, key
  findings, executive summary) against the numbers R produced for that part of the
  report: estimates and CIs (an estimate with its CI must match one result row),
  p-values, age groups, definitions, survey year. Numbers it cannot find are
  green. Background statistics (deaths, global figures) come from the
  LLM's own knowledge, so they are always green: check them against the
  cited source. Every number checked, with its sentence and result, is in
  `outputs/<ISO>-<year>_report_number_check.csv`
  (`scripts/functions/report_number_check.R`).

## Smoke test

`tests/smoke/run_smoke_test.R` runs `0_main script.R` on
the EXAMPLE survey in a fresh R process, with the LLM switched off, and checks
that every step wrote its output. GitHub Actions runs it on every push. To run
it yourself, open that file in RStudio and press Source, or in the R console:

```
source("tests/smoke/run_smoke_test.R")
```

See `tests/smoke/README.md` for details.
