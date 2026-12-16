# =====================================================================
# SURVEY SETTINGS
# =====================================================================
# One file like this per survey, in the survey's data_input folder
# (surveys/<survey>/data_input/survey_config.R). To start a new survey:
#   1. Copy the whole EXAMPLE folder and rename the copy, e.g. Country-2026
#   2. Put the survey's input files in its data_input folder
#   3. Edit the settings below
#   4. Run scripts/0_main script.R and pick the survey from the list
#
# This file only sets values; the main script reads it and checks them.
# Only EXAMPLE is kept in git; your own survey folders stay on your
# computer (see .gitignore), so back them up yourself.
# =====================================================================

# ---- Survey and country ---------------------------------------------
country = "Tonga"      # as it should appear in the reports
country_iso = "TON"           # 3-letter ISO code; input files are named <ISO>_data.xlsx etc.
cvd_iso = "TON"               # country whose CVD risk chart to use; "" uses country_iso.
                              # (EXAMPLE uses Kenya's chart because "ISO" is not a real country)
survey_year = 2026
previous_survey_year = 2017   # year of the previous survey you compare with (scripts 6 to 8)

# "english", "french", "arabic", "spanish", "russian", or "other"
# ("other" uses the matrix column named "specify")
language = "english"

# ---- Report settings ------------------------------------------------
report_significance = "Yes"   # "Yes" or "No": mention significant changes in the narrative
demographics_section_header = "Demographics"   # as written in the input matrix
min_denominator = 100         # estimates with fewer respondents are not shown
report_title = ""             # title on the report's cover page; "" = "<country> STEPS Survey <survey_year>"

# ---- Stratifiers ----------------------------------------------------
column_stratifier = c("sex")
row_stratifiers = c("agerange")
row_stratifier_titles = c("Age group (years)")
# Example with two row stratifiers:
#   row_stratifiers = c("agerange", "province")
#   row_stratifier_titles = c("Age group (years)", "Province")

vars_exempt_77_88 = c()       # variables where 77/88 are real values, not missing codes

# ---- Input files -----------------------------------------------------
# Put the input files in this survey folder's data_input folder, named
# after country_iso (outputs go to this survey folder's outputs folder):
#   <ISO>_data.xlsx                  survey dataset                (required)
#   <ISO>_xls_form.xlsx              XLSForm questionnaire         (required)
#   <ISO>_input_matrix.xlsx          indicator matrix              (required)
# and the previous survey's data, named in data_for_comparison below (optional)

# ---- Comparison with the previous survey (scripts 6 to 8) -----------
# The comparison runs only when the previous survey's data file is in
# data_input under the name given here (change it to your file's name,
# e.g. "TON_2017.xlsx"). Without the file, scripts 6 to 8 are skipped and
# the main script says so. Set previous_survey_year to that survey's year.
data_for_comparison = "TON_data_for_comparison_2017.xlsx"

# ---- LLM for draft report text (scripts 4 and 7) --------------------
# use_llm = FALSE writes placeholder text instead of calling the LLM, so the
# whole pipeline runs without an API key (EXAMPLE and the smoke test do this).
# Set it to TRUE for a real survey.
use_llm = TRUE
# Which LLM: "groq", "openai", "claude", "gemini" or "openrouter".
# llm_model = "" uses the provider's default model; or name one, e.g.
# "gemini-4-hydrogen". Defaults and model lists: see README.md.
# API keys do not go here: they go in the .Renviron file (see README.md).
llm_provider = "claude"
llm_model = "claude-opus-5-5"
llm_max_retries = 5           # retries after rate limits or server errors
