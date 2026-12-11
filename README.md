# STEPS data analysis

R scripts that turn a WHO STEPS survey dataset (the WHO STEPwise approach to
noncommunicable disease risk-factor surveillance) into report-ready outputs:
a data book, a fact sheet, a draft narrative report, infographic data and,
when an earlier survey round is available, a comparative analysis and a
comparative fact sheet. Outputs are Word and Excel files built from the
templates in `STEPS_data_analysis/templates/`.

This repository is a fork of the WHO NCD Surveillance STEPS toolkit. The
full user guide is in
[`STEPS data analysis - User Guide_Aug_2026.pdf`](STEPS%20data%20analysis%20-%20User%20Guide_Aug_2026.pdf).

## Repository layout

```
STEPS.Rproj                     RStudio project file
STEPS_data_analysis/
  data_input/                   Survey data and indicator matrix (ISO_* placeholders)
  scripts/
    0_main script.R             Entry point: settings, then runs steps 1 to 8
    1a ... 8_*.R                Pipeline steps (see below)
    functions/                  Shared helpers, table formatting, CVD risk reference data
  templates/                    Word and Excel templates used for the outputs
  API comparisons ppt/          Slides comparing LLM API options
```

Outputs are written to `STEPS_data_analysis/outputs/` (created on first run),
and intermediate files to `STEPS_data_analysis/temp/`.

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
     "patchwork", "rstudioapi"
   ))
   ```

3. Put your survey files in `STEPS_data_analysis/data_input/`, replacing
   `ISO` in each file name with your country's 3-letter ISO code:

   | File | Used by | Contents |
   |---|---|---|
   | `ISO_data.xlsx` | 1b | Current survey dataset |
   | `ISO_xls_form.xlsx` | 1b | XLSForm questionnaire (labels and choices) |
   | `ISO_input_matrix.xlsx` | 1a onwards | Indicator matrix (`indicators` sheet) |
   | `ISO_data_for_comparison.xlsx` | 6 | Previous survey round, only for comparative outputs |

4. Open `STEPS.Rproj`, then open `STEPS_data_analysis/scripts/0_main script.R`
   and edit the settings at the top:

   | Setting | Meaning |
   |---|---|
   | `country_ISO` | 3-letter ISO code; must match the input file names. The script stops if left as `"ISO"`. |
   | `CVD_ISO` | Country used for the CVD risk charts (normally the same as `country_ISO`) |
   | `country`, `survey_year`, `previous_survey_year` | Used in titles and the comparative analysis |
   | `language` | Output language: English, French, Arabic, Spanish, Russian or other |
   | `demog_section_header` | Name of the demographics section, as written in the matrix |
   | `col_strat_variable`, `row_strat_variables`, `row_strat_variable_titles` | Table stratifiers (default: sex by age group) |
   | `report_signf` | Whether to report significance in comparisons |
   | `denom_limit` | Minimum unweighted denominator for an estimate (default 100) |
   | `llm_provider`, `llm_base_url`, `llm_model`, `llm_max_retries` | LLM settings for steps 4 and 7 (Groq by default, or OpenAI or any OpenAI-compatible endpoint) |

5. Only for the LLM-drafted narrative in steps 4 and 7: copy `.Renviron.example`
   to `.Renviron` next to `STEPS.Rproj` and put your key in it as
   `LLM_API_KEY=...` (Groq keys: <https://console.groq.com/keys>). The main
   script reads it at start-up, and `.Renviron` is ignored by git, so never
   paste the key into the scripts.

## Running the analysis

Run `0_main script.R` from top to bottom (in RStudio, **Source**). It sets the
working directory to `STEPS_data_analysis/`, creates `outputs/`, loads the
packages and then sources each step in order:

| Step | Script | What it does | Needs |
|---|---|---|---|
| 1a | `1a_matrix_validation.R` | Loads the indicator matrix and checks it for errors | required |
| 1b | `1b_data_processing_script.R` | Cleans the survey data, applies labels, checks weights, builds the analysis dataset | required |
| 2 | `2_databook_generation.R` | Data book (Word) with a table per indicator | 1a, 1b |
| 3 | `3_factsheet_generation.R` | Fact sheet (Word) | 1a, 1b |
| 4 | `4_generating_numbers_plus_narrative.R` | Report numbers plus a draft narrative per section (uses the LLM) | 1a, 1b, API key |
| 5 | `5_generating_data_for_infographics.R` | Excel data for the infographic charts | 1a, 1b |
| 6 | `6_comparative_data_and_matrix_processing.R` | Processes the previous survey and builds comparison matrices | 1a, 1b, comparison data |
| 7 | `7_comparative_analysis.R` | Comparative report sections (uses the LLM) | 6, API key |
| 8 | `8_comparative_factsheet.R` | Comparative fact sheet (Word) | 6 |

Steps 1a and 1b must always run first. Steps 2 to 5 are independent of each
other, as are 7 and 8 once 6 has run. To produce only some outputs, comment out
the `source(...)` lines you don't need in the main script. Without a previous
survey, comment out steps 6 to 8; without an API key, comment out 4 and 7.

Output file names start with `<ISO>-<survey_year>`. Most Word outputs also
carry a timestamp, so earlier runs are kept; comparative report sections go to
`outputs/comparative/`.

## Smoke test

`STEPS_data_analysis/tests/smoke/run_smoke_test.R` runs every step on a small
synthetic dataset, with the LLM calls stubbed out, and checks that each step
writes its outputs. GitHub Actions runs it on every push. To run it yourself,
open that file in RStudio and press Source, or in the R console:

```
source("STEPS_data_analysis/tests/smoke/run_smoke_test.R")
```

See `STEPS_data_analysis/tests/smoke/README.md` for options.
