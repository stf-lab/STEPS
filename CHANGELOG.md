# Changelog

Changes made in this fork compared with the WHO NCD Surveillance STEPS
toolkit it was copied from. The newest changes come first.

**Keeping this file up to date:** when you change something people will
notice (a setting, a file location, a new step, a fix), add a line under the
newest date heading, or add a new heading with today's date. Write what
changed and what users need to do about it, not how the code works. Commit
this file together with the change itself.

## 16 December 2026 (main)

### Report font is now Segoe UI (nothing to install)
- The Word report, its tables and the charts use Segoe UI, which comes with
  Windows; the infographic workbook (`templates/infographic charts.xlsx`)
  uses it too. If Segoe UI is missing (Mac/Linux), Arial is used, with no
  message.
- No font install any more: the `fonts/` folder and the main script's font
  reminder are gone. If you installed Noto Sans earlier you can keep it or
  uninstall it; it is no longer used.

### README brought up to date
- `README.md` rewritten for the current pipeline: what you need (Windows,
  R, RStudio, Excel, Word, nothing else), setup once per computer (packages
  installed by the main script), starting
  a new survey, the LLM key in `.Renviron`, the step order (3b charts, 4
  infographics, 5 report, 6 to 8 comparison), a table of every output file,
  the report's parts, and a short troubleshooting list.
- `tests/smoke/README.md` and the comments in `run_smoke_test.R` now give
  the root paths (`tests/smoke/...`, no `STEPS_data_analysis/`).
- The GitHub smoke test (`.github/workflows/smoke-test.yml`) works again:
  root paths, and it installs `devEMF`, `pdftools` and `magick`. The smoke
  test now checks `temp/data_infographics.xlsx` instead of the old
  `outputs/data_fromR.xlsx`.

### Report design and checks (also 16 December)
- Report font (now Segoe UI, see above). Green chapter opener pages, running
  headers; look set in `scripts/functions/report_design.R` and
  `templates/section_template.docx`.
- Every number in the AI text is checked against the R results: numbers not
  confirmed are highlighted green (yellow stays for text that needs a
  person), and all checks are listed in
  `outputs/<ISO>-<year>_report_number_check.csv`.
- The executive summary starts with six headline figures (chosen in
  `headline_choices` at the top of `3b_report_charts.R`).
- Chart values are plain bold dark text; tables show "%" only on
  percentages and have a "Sex" header.
- The icons in `templates/infographic charts.xlsx` are now vector (SVG), so
  infographic pages stay sharp in the report and PDF.

## 15 December 2026 (branch `STEPS-AI-model-change`)

### All infographics in one PDF
- Step 4 now saves all infographic pages in one PDF,
  `outputs/<ISO>-<year>_infographics_<date>_<time>.pdf` (vector, one full A4 page per
  infographic, made by Word from the same pages as the report, so the
  background colour reaches the page edges). The single pages (PDF and the EMF pictures the report uses)
  are in `temp/infographics_pdf/` and `temp/emf/`. The old
  `outputs/infographics/` folder is removed on the next run.
- The infographic data file is now `temp/data_infographics.xlsx` (was
  `outputs/data_fromR.xlsx`, which is deleted on the next run). The
  infographic workbook in `outputs/` is saved with its links pointing there.
- Fixed: infographics that are narrower or wider than A4 are now padded with
  their background colour so the printed page fills the whole sheet.

### Survey folder renamed to SURVEYS
- The folder holding the survey folders is now `SURVEYS/` (capitals) instead
  of `surveys/`. On Windows your own survey folders keep working either way;
  on Mac or Linux move them into `SURVEYS/`.

### Scripts 4 and 5 swapped to match the run order
- The infographics script is now `scripts/4_generating_data_for_infographics.R`
  and the report script `scripts/5_generating_numbers_plus_narrative.R`, so
  the numbers follow the order the main script runs them (the report needs
  the infographic pages). Nothing else changed. If you have your own copy of
  the main script, update its two `source(...)` lines.
- The main script's comments now have one banner per step (Setup 1 to 7,
  Step 1a to Step 8).

### One-click start from STEPS.Rproj
- Double-clicking `STEPS.Rproj` now opens RStudio with
  `scripts/0_main script.R` already open (done by the new `.Rprofile` in the
  top folder); click **Source** to run the analysis. `run_analysis.R` in the
  top folder does the same from there. Your own `~/.Rprofile`, if you have
  one, is still loaded. Rscript runs (smoke test) are unaffected.
- `STEPS.Rproj` and `CHANGELOG.md` are no longer listed in `.gitignore`, so
  both are kept in the repository.

### Live figure and table numbers in the report
- Figure and table captions are now Word captions (style "caption") with
  automatic numbers, and every "Figure N" / "Table N" in the text is a
  cross-reference to its caption. Word updates them (and the table of
  contents) when the report is opened; after deleting or adding a figure or
  table in Word, press Ctrl+A then F9 to renumber. Insert Caption in Word
  continues the same numbering.

### Tables for subsections without a chart
- In the combined report, every results subsection that has no chart now gets
  a table of its indicators ("Table N. <subsection>", numbered through the
  report): total, by sex and by age group, each estimate with its 95% CI
  under it in small grey. Built in R from the same numbers the LLM gets, so
  nothing is prepared by hand. The LLM text cites the table by its number.

### Report text that needs a person is highlighted in yellow
- In the combined report, placeholders in square brackets (e.g. "[INSERT
  SCALE: e.g., SECA 877]") and sentences where the LLM writes about itself
  or missing data ("I can't ...", "not provided", "please provide") are
  highlighted in yellow, as are the executive summary's number-check notes.
- A subsection whose table has no values (no data, or fewer than
  `min_denominator` respondents) no longer goes to the LLM: it gets a yellow
  note instead. The LLM prompts now forbid such remarks and placeholders.
- At the end of step 4 the console lists every chapter and part with
  yellow text.

### Report front matter and opening chapters
- The combined report now opens with: a full-page STEPS green cover (report
  title, country, year), a table of contents (Word offers to update it on
  opening), Foreword and Acknowledgements pages (title only), a one-page
  executive summary drafted by the LLM from the findings text it wrote, and
  chapters 1 Introduction, 2 WHO STEPS Survey, 3 Survey Methodology (title
  only). The result chapters follow, numbered from 4.
- The executive summary may quote only numbers found in the report text; R
  checks this, asks the LLM once to fix any that are not, and flags any left
  in red under the summary.
- New optional setting `report_title` in `survey_config.R` (cover title;
  empty = "STEPS Survey", with the country and year on their own lines under it). The page and chapter lists are at
  the top of script 4.

### Tidier output folder, comparison only with comparison data
- `survey_config.R` now lives in the survey's `data_input/` folder, next to
  the other inputs. A `survey_config.R` directly in the survey folder (the
  old place) still works; if both exist, the one in `data_input/` is used.
- `outputs/` now holds only final outputs (data processing report, data
  book, fact sheet, combined report, infographic workbook and its data,
  comparative sections and fact sheets) plus the picture folders
  `charts/` (`emf/` and `png/`) and `infographics/` (`emf/` and `pdf/`).
- Intermediate files moved to the survey's `temp/` folder: `report sections/`,
  `figure_list.csv` and the
  comparison chart pictures (`comparative_plots/`). Old `outputs/report
  sections` and `outputs/comparative/temp_plots` folders can be deleted.
- Steps 6 to 8 (comparison) now run only when the previous survey's data is
  in `data_input/`; otherwise the main script says so and skips them. Its
  name is set in the new setting `data_for_comparison` in `survey_config.R`
  (default `"data_for_comparison.xlsx"`; the old name
  `<ISO>_data_for_comparison.xlsx` is still found, with a note to rename it).
  Add the line `data_for_comparison = "data_for_comparison.xlsx"` to your own
  survey configs. The start-up
  summary shows whether the comparison will run.
- EXAMPLE's comparison dataset is now a smaller sample (304 people) of a
  2017 round, so the comparison steps can be tried quickly.

### Numbered charts and infographic pages in the narrative report
- New step `scripts/3b_report_charts.R` (run by the main script after the
  fact sheet): one chart per key fact sheet indicator, numbered in report
  order, saved as EMF (vector, transparent background, used in the report) in
  `outputs/charts/emf/` and as PNG (300 dpi) in `outputs/charts/png/`, with
  `figure_list.csv`.
- The draft report (step 4) now places each chart under the text of its
  subsection with the caption "Figure N. Title", and the LLM is told the
  figure numbers and values so the text cites them as "Figure N".
- Step 5 now runs before step 4. On Windows with Excel it prints each
  infographic sheet to an exact A4 page (`outputs/infographics/pdf/`) and
  copies it as a vector picture (`outputs/infographics/emf/`, made by Excel
  itself, no extra software; PNG fallback), and the report starts each
  matching section with that page as a full page. When Excel refuses to
  print a sheet it tries again without the print area, then from a copy of
  the sheet, and the console shows each reason.
- The main script now installs any missing package from its list before
  loading them (devEMF, pdftools and magick are new).
- Infographic pages fill the whole A4 page: the white border is cut off,
  the picture is enlarged to the page edges (not stretched) and any space
  left is filled with the infographic's background colour. In Word the picture is placed at the
  page corner at exactly A4 size, so no white strip is left at the bottom.
- Charts are EMF (vector, in the report) and PNG, transparent background; "Age group (years)"
  sits under the bars. Each infographic sheet is exported on its own and
  the console lists every sheet as printed or FAILED. Fixed the page number
  showing twice in the combined report.
- Rounded chart shapes: doughnut values are arcs with round ends on a grey
  ring, bars have rounded tops and the overview has rounded progress bars.
- Two extra cascade charts to compare with the bar cascade: a flow (Sankey)
  diagram for hypertension and a descending funnel for diabetes. Both are
  numbered with the other figures.
- The API key has one setting only: `LLM_API_KEY=<key of the provider in
  survey_config.R>` in `.Renviron`. Lines such as `GROQ_API_KEY=` or
  `API_KEY=` are no longer read: replace them with `LLM_API_KEY=`.
- `.Renviron.example` is back in the repository; the main script copies it
  to `.Renviron` when that file is missing. Edit the example to change what
  new users get.

### Fixed input and output folders
- `input_dir` and `output_dir` are no longer settings: inputs are always in
  the survey folder's `data_input/`, outputs in its `outputs/`. Delete the
  two lines from your own `survey_config.R` files (if left, they are ignored
  with a note).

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
