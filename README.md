# STEPS data analysis

R scripts that turn a WHO STEPS survey dataset (the WHO STEPwise approach to
noncommunicable disease risk-factor surveillance) into report-ready outputs:
a data book, a fact sheet, numbered charts, A4 infographic pages, a draft
narrative report (text drafted by an LLM, every number, table and chart made
in R) and, when an earlier survey round is available, a comparative analysis
and comparative fact sheets. Outputs are Word, Excel and PDF files built
from the templates in `templates/`.

This repository is a fork of the WHO NCD Surveillance STEPS toolkit. The
full user guide of the original toolkit is in
[`STEPS data analysis - User Guide_Aug_2026.pdf`](STEPS%20data%20analysis%20-%20User%20Guide_Aug_2026.pdf).
What changed in this fork, and what to do about it, is in
[`CHANGELOG.md`](CHANGELOG.md).

## What you need

- **Windows** with **R** (4.2 or newer), **RStudio**, **Microsoft Excel**
  and **Microsoft Word**. Nothing else needs to be installed. Excel and Word
  are only needed for the infographic pages (step 4); without them the
  other outputs are still made and the report has no infographic pages.
  Steps 1 to 3b and 5 to 8 also run on Mac or Linux.
- **Internet access** on the first run (R installs the packages it needs)
  and for the LLM-drafted text. Some office networks block the LLM
  providers' addresses; if the LLM calls time out, try another network.
- An **API key** from one LLM provider, only if you want the report text
  drafted by an LLM (see [LLM for the report text](#llm-for-the-report-text)).
  Without one, everything runs and the report gets placeholder text.

## Repository layout

```
run_analysis.R                  START HERE: open in RStudio and click Source
STEPS.Rproj, .Rprofile          RStudio project (optional): opens the main script when double-clicked
.Renviron.example               Template for .Renviron, the file that holds your LLM API key
CHANGELOG.md                    What changed in this fork
fonts/                          Noto Sans, the report font (install once, see Setup)
SURVEYS/                        One folder per survey (only EXAMPLE is in git)
  EXAMPLE/
    data_input/                 Inputs: data, XLS form, indicator matrix, survey_config.R,
                                optional data_for_comparison.xlsx (small synthetic demo data)
    outputs/                    Created on first run: final outputs only
    temp/                       Created on first run: intermediate files (emptied each run)
scripts/
  0_main script.R               Picks a survey, then runs steps 1a to 8
  1a ... 8_*.R                  Pipeline steps (see below)
  functions/                    Shared helpers: analysis, report design, number check,
                                survey settings loader, table formatting, CVD risk data
templates/                      Word and Excel templates used for the outputs
tests/smoke/                    Smoke test: runs the whole pipeline on EXAMPLE
.github/workflows/              GitHub Action that runs the smoke test
API comparisons ppt/            Slides comparing LLM API options
```

The scripts hold no survey-specific settings. Each survey's settings, input
files and outputs live together in its own folder under `SURVEYS/`.

Survey folders are listed in `.gitignore`, so your survey data and results
are never uploaded to GitHub. The one exception is `SURVEYS/EXAMPLE/`, the
demo survey, which stays in the repository as a template (its `outputs/`
and `temp/` are still ignored). Because git does not keep your own survey
folders, back them up yourself (for example to OneDrive).

## Setup (once per computer)

1. Install R, RStudio, and have Excel and Word installed.
2. Get this repository: clone it with GitHub Desktop, or download it as a
   ZIP from GitHub and unzip it.
3. Install the report font: open the `fonts/` folder, select the four
   `NotoSans-*.ttf` files, right-click > **Install**, then restart RStudio.
   Without it the report and charts use Calibri, and the main script prints
   a reminder.
4. R packages install themselves: the main script installs any missing
   package the first time it runs (this takes a few minutes). The only one
   needed before that is `rstudioapi`; if R says it is missing, run
   `install.packages("rstudioapi")` in the RStudio console.

## Start a new survey

1. Copy `SURVEYS/EXAMPLE` and rename the copy, for example
   `SURVEYS/Country-2026`.
2. Put the survey's files in its `data_input/` folder, replacing `ISO` in
   each file name with the `country_iso` code from `survey_config.R` (for
   example `TON_data.xlsx`). If a required file is missing, the main script
   stops at the start and lists it:

   | File | Used by | Contents |
   |---|---|---|
   | `ISO_data.xlsx` | 1b | Current survey dataset |
   | `ISO_xls_form.xlsx` | 1b | XLSForm questionnaire (labels and choices) |
   | `ISO_input_matrix.xlsx` | 1a onwards | Indicator matrix (`indicators` sheet) |
   | `data_for_comparison.xlsx` | 6 | Previous survey round (optional). Steps 6 to 8 run only when this file is there; its name is set in `data_for_comparison` |

3. Edit the survey's `data_input/survey_config.R` in RStudio. It is a short
   R file that only sets values, and each setting is explained in it (a
   `survey_config.R` directly in the survey folder, as in older survey
   folders, is also found):

   | Setting | Meaning |
   |---|---|
   | `country`, `country_iso` | Country name as printed in the reports; 3-letter ISO code, which must match the input file names |
   | `cvd_iso` | Country whose CVD risk chart to use; `""` uses `country_iso` |
   | `survey_year`, `previous_survey_year` | Year of this survey, and of the comparison data (steps 6 to 8) |
   | `language` | Output language: english, french, arabic, spanish, russian or other |
   | `report_significance` | `"Yes"` or `"No"`: whether to report significant changes in comparisons |
   | `demographics_section_header` | Name of the demographics section, as written in the matrix |
   | `min_denominator` | Minimum unweighted denominator for an estimate (default 100) |
   | `report_title` | Title on the report cover; `""` = "STEPS Survey", with the country and year printed under it |
   | `column_stratifier`, `row_stratifiers`, `row_stratifier_titles` | Table stratifiers (default: sex by age group) |
   | `vars_exempt_77_88` | Variables where 77 and 88 are real values, not missing codes |
   | `data_for_comparison` | File name of the previous survey's data in `data_input/` (default `"data_for_comparison.xlsx"`). Without that file, steps 6 to 8 are skipped |
   | `use_llm` | `TRUE` to draft report text with an LLM (needs an API key); `FALSE` writes placeholder text. EXAMPLE has `FALSE` |
   | `llm_provider`, `llm_model` | Which LLM drafts the text in steps 5 and 7, and which model (see below) |
   | `llm_max_retries` | How often to retry after rate limits or server errors (default 5) |

   If a setting is missing or wrong, the main script stops at the start and
   lists what to fix.

## LLM for the report text

Only needed when `use_llm = TRUE`. R computes every number, table and chart;
the LLM only writes the text around them (steps 5 and 7).

1. Choose the provider and model in the survey's `survey_config.R`. One
   example per provider (pick one pair):

   ```r
   llm_provider = "groq";       llm_model = "openai/gpt-oss-120b"
   llm_provider = "openai";     llm_model = "gpt-6.2-sol"
   llm_provider = "claude";     llm_model = "claude-haiku-5-5"
   llm_provider = "gemini";     llm_model = "gemini-4-hydrogen"
   llm_provider = "openrouter"; llm_model = "anthropic/claude-sonnet-5-5"
   ```

   With `llm_model = ""` each provider uses its default: the models above,
   except OpenRouter, whose default is `openai/gpt-oss-120b` (all current in
   December 2026). The script prints the provider and model it uses.
   [OpenRouter](https://openrouter.ai/models) is one account and one key for
   models from many companies. Providers retire models over time; if a call
   fails because the model is not found, pick a current one from
   [Groq](https://console.groq.com/docs/models),
   [OpenAI](https://developers.openai.com/api/docs/models),
   [Claude](https://platform.claude.com/docs/en/about-claude/models/overview),
   [Gemini](https://ai.google.dev/gemini-api/docs/models) or
   [OpenRouter](https://openrouter.ai/models).

2. Put your API key in the file `.Renviron` in the top folder of the
   repository (next to `run_analysis.R`). `.Renviron` is a plain text file
   that R reads when it starts. The main script creates it on its first run,
   as a copy of `.Renviron.example`, with one empty line:

   ```
   LLM_API_KEY=
   ```

   Open it in RStudio (Files pane; turn on **Show Hidden Files** if you don't
   see it), paste the key of the provider set in `survey_config.R` after the
   `=`, save, and restart R (**Session > Restart R**). When you switch
   provider, replace the key. Get keys at
   [Groq](https://console.groq.com/keys),
   [OpenAI](https://platform.openai.com/api-keys),
   [Claude](https://platform.claude.com/settings/keys),
   [Gemini](https://aistudio.google.com/apikey) or
   [OpenRouter](https://openrouter.ai/settings/keys).
   Git ignores `.Renviron`, so your key is never uploaded. Never put a key in
   a script or in `survey_config.R`.

## Running the analysis

Open `run_analysis.R` in RStudio and click **Source** (or double-click
`STEPS.Rproj`, which opens RStudio with `scripts/0_main script.R` in the
editor, and click **Source** there). `run_analysis.R` shows a short
checklist and waits for Enter, then runs the main script. The main script
asks which survey folder to analyse (to skip the question, write the folder
name in `survey_folder = ""` near its top), reads that survey's
`survey_config.R`, installs and loads the packages, and runs each step in
order:

| Step | Script | What it does | Needs |
|---|---|---|---|
| 1a | `1a_matrix_validation.R` | Loads the indicator matrix and checks it for errors | required |
| 1b | `1b_data_processing_script.R` | Cleans the survey data, applies labels, checks weights, builds the analysis dataset; empties `temp/` | required |
| 2 | `2_databook_generation.R` | Data book (Word), a table per indicator | 1a, 1b |
| 3 | `3_factsheet_generation.R` | Fact sheet (Word) | 1a, 1b |
| 3b | `3b_report_charts.R` | Numbered charts of the key fact sheet indicators and the headline figures (EMF and PNG) | 1a, 1b |
| 4 | `4_generating_data_for_infographics.R` | Infographic data, the infographic workbook, and every infographic as a full A4 page (Excel and Word on Windows) | 1a, 1b |
| 5 | `5_generating_numbers_plus_narrative.R` | The combined narrative report (Word): text by the LLM, numbers, tables and charts by R, infographic page at the start of each section, number check | 1a, 1b, 3b, 4; API key if `use_llm = TRUE` |
| 6 | `6_comparative_data_and_matrix_processing.R` | Processes the previous survey and builds comparison matrices | comparison data |
| 7 | `7_comparative_analysis.R` | Comparative report sections (uses the LLM) | 6 |
| 8 | `8_comparative_factsheet.R` | Comparative fact sheets (Word) | 6 |

Steps 1a and 1b must always run first. To skip an output, put `#` in front
of its `source(...)` line in the main script. Steps 6 to 8 run only when
the previous survey's data is in `data_input/`; without it the main script
prints a message and skips them. Close the survey's output files in Word
and Excel before running, or they cannot be overwritten.

## Outputs

Final files go to `SURVEYS/<survey>/outputs/`. Names start with
`<ISO>-<survey_year>` and most carry a date and time, so earlier runs are
kept (delete old ones yourself):

| File | Made by |
|---|---|
| `Data processing report.docx` | 1b: data cleaning log |
| `<ISO>-<year>_Databook_<date>_<time>.docx` | 2 |
| `<ISO>-<year>_Fact_Sheet_<date>_<time>.docx` | 3 |
| `charts/emf/`, `charts/png/` | 3b: `fig01_<indicator>.emf` and so on, plus `headline_figures` and `overview_selected_risk_factors` |
| `<ISO>-<year>-infographic charts.xlsx` | 4: the infographic workbook filled with this survey's numbers |
| `<ISO>-<year>_infographics_<date>_<time>.pdf` | 4: all infographics, one full A4 page each |
| `<ISO>-<year>_Combined_Narrative_Report_<date>_<time>.docx` | 5: the report |
| `<ISO>-<year>_report_number_check.csv` | 5: every number in the AI text and whether R confirmed it |
| `comparative/<section>.docx` | 7: comparative report sections |
| `<ISO>-<year>_Comparative_Factsheet_...docx`, `<ISO>-<year>_Sex_Comparative_Factsheet_...docx` | 8 |

Intermediate files go to `SURVEYS/<survey>/temp/`, which step 1b empties at
the start of each run: databook parts, report section files, the figure
list (`figure_list.csv`), the headline figures list, the infographic data
(`data_infographics.xlsx`), single infographic pages (`infographics_pdf/`
and `emf/`) and the comparison chart pictures. The files in `templates/`
are never changed by a run.

## The report

- **Front matter.** Cover (report title, country, year), table of contents,
  Foreword and Acknowledgements (titles only, to fill in), an executive
  summary drafted by the LLM with a row of six headline figures at the top,
  and chapters 1 to 3 (titles only). Result chapters follow from 4, each
  with a green chapter opener page. The page and chapter lists are at the top
  of script 5; the look (font, colours) is set in
  `scripts/functions/report_design.R` and `templates/section_template.docx`.
- **Charts (step 3b).** One chart per key fact sheet indicator (rows of the
  input matrix with a `factsheet_desc`), numbered in report order. A single
  prevalence gets doughnuts for both sexes, men and women (95% CI under each)
  and bars by age group with 95% CI; an indicator with categories gets a
  segmented doughnut; diagnosed / treated / controlled becomes a care
  cascade (plus a flow chart for hypertension and a funnel for diabetes).
  Charts are EMF (vector, transparent background, editable in Word or
  PowerPoint) with PNG copies for slides or e-mail. Colours, the CI style
  and which indicators get a headline tile (`headline_choices`) are set at
  the top of `3b_report_charts.R`.
- **Tables.** A results subsection without a chart gets a table of its
  indicators (total, by sex, by age group, with 95% CI), built in R.
- **Figure and table numbers.** The LLM is given the figures and tables of
  each subsection and cites them as "Figure N" / "Table N". Captions and
  these references are live Word fields: after adding or deleting a figure
  or table in Word, press Ctrl+A then F9 to renumber. Word offers to update
  the fields (and the table of contents) when the report opens: click Yes.
- **Infographic pages (step 4).** Excel fills `templates/infographic charts.xlsx`
  with the survey's numbers, prints each sheet (Tobacco, Alcohol Use,
  Diet ...) to one A4 page, and copies it as a vector picture (EMF); the
  report starts each matching section with that page. If Excel cannot make
  the EMF, a picture (PNG) of the page is used. The console lists each sheet
  as printed or FAILED. To change an infographic's design, edit
  `templates/infographic charts.xlsx`; which sheet goes with which section is
  set in `infographic_sections` in step 4.

### Highlights in the report: yellow and green

- **Yellow = text that needs a person**: placeholders such as
  `[insert country name]`, notes where the LLM writes about itself or
  missing data, subsections without results. The console lists them at the
  end of step 5.
- **Green = a number not confirmed against the R results.** Step 5 checks
  every number in the AI text against the numbers R produced for that part
  of the report: estimates and CIs, p-values, age groups, definitions,
  survey year. Numbers it cannot find are green. Background statistics
  (deaths, global figures) come from the LLM's own knowledge, so they are
  always green: check them against the cited source. Every number checked,
  with its sentence and result, is in `<ISO>-<year>_report_number_check.csv`.

Remove the highlights in Word once a person has checked the text.

## Smoke test

`tests/smoke/run_smoke_test.R` runs `0_main script.R` on the EXAMPLE survey
in a fresh R process, with the LLM switched off, and checks that every step
wrote its output. Run it after changing the scripts: open the file in
RStudio and click **Source**, or in the R console:

```r
source("tests/smoke/run_smoke_test.R")
```

Add `smoke_test_args = "--survey=Country-2026"` before sourcing to run it on
one of your own surveys. See `tests/smoke/README.md`.

`.github/workflows/smoke-test.yml` is meant to run the same test on GitHub
on every push. It still points to the old `STEPS_data_analysis/` folder and
does not install `devEMF`, `pdftools` and `magick`, so on GitHub it
currently fails; it needs updating (or removing) before it is useful.

## Troubleshooting

- **"Package ... not found" on the first run**: run the main script again
  once the packages are installed; if it is `rstudioapi`, see Setup step 4.
- **The LLM calls time out**: the network may block the provider. Try
  another network (for example a phone hotspot), or set `use_llm = FALSE`.
- **"Model not found"**: the provider retired the model; pick a current one
  (links above).
- **An infographic sheet is FAILED or missing**: close Excel (and the
  infographic workbook) and run again; the console shows Excel's reason.
- **The report uses Calibri**: Noto Sans is not installed (Setup step 3).
