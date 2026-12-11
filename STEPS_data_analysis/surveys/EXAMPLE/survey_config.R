# =====================================================================
# SURVEY SETTINGS
# =====================================================================
# One file like this per survey. To start a new survey:
#   1. Copy the whole EXAMPLE folder and rename the copy, e.g. Moldova-2026
#   2. Put the survey's input files in its data_input folder
#   3. Edit the settings below (in RStudio)
#   4. Run scripts/0_main script.R and pick the survey from the list
#
# This file only sets values; the main script reads it and checks them.
# Only EXAMPLE is kept in git; your own survey folders stay on your
# computer (see .gitignore), so back them up yourself.
# =====================================================================

# ---- Survey and country ---------------------------------------------
country = "COUNTRY NAME"      # as it should appear in the reports
country_iso = "ISO"           # 3-letter ISO code; input files are named <ISO>_data.xlsx etc.
cvd_iso = "KEN"               # country whose CVD risk chart to use; "" uses country_iso.
                              # (EXAMPLE uses Kenya's chart because "ISO" is not a real country)
survey_year = 2026
previous_survey_year = 2017   # the survey you compare with in scripts 6 to 8

# "english", "french", "arabic", "spanish", "russian", or "other"
# ("other" uses the matrix column named "specify")
language = "english"

# ---- Report settings ------------------------------------------------
report_significance = "Yes"   # "Yes" or "No": mention significant changes in the narrative
demographics_section_header = "Demographics"   # as written in the input matrix
min_denominator = 100         # estimates with fewer respondents are not shown

# ---- Stratifiers ----------------------------------------------------
column_stratifier = c("sex")
row_stratifiers = c("agerange")
row_stratifier_titles = c("Age group (years)")
# Example with two row stratifiers:
#   row_stratifiers = c("agerange", "province")
#   row_stratifier_titles = c("Age group (years)", "Province")

vars_exempt_77_88 = c()       # variables where 77/88 are real values, not missing codes

# ---- Input files ----------------------------------------------------
# Paths are relative to this survey folder. Leave "" to use the default
# name shown on the right.
data_file = ""                # data_input/<ISO>_data.xlsx
xls_form_file = ""            # data_input/<ISO>_xls_form.xlsx
input_matrix_file = ""        # data_input/<ISO>_input_matrix.xlsx
comparison_data_file = ""     # data_input/<ISO>_data_for_comparison.xlsx (scripts 6 to 8)

# ---- LLM for draft report text (scripts 4 and 7) --------------------
# use_llm = FALSE writes placeholder text instead of calling the LLM, so the
# whole pipeline runs without an API key (EXAMPLE and the smoke test do this).
# Set it to TRUE for a real survey.
use_llm = FALSE
# API key: your own survey folders are not uploaded by git, so you can put
# the key in llm_api_key there. EXAMPLE IS uploaded by git: never put a real
# key in this file. If llm_api_key is "", the key is read from LLM_API_KEY in
# the .Renviron file (see .Renviron.example).
llm_api_key = ""
llm_provider = "groq"         # "groq" or "openai"
llm_base_url = ""             # optional: any OpenAI-compatible endpoint
llm_model = ""                # leave "" to pick the best available model
llm_max_retries = 5
