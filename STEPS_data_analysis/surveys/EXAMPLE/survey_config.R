# =====================================================================
# SURVEY SETTINGS
# =====================================================================
# One file like this per survey. To start a new survey:
#   1. Copy the whole EXAMPLE folder and rename the copy, e.g. Country-2026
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

# ---- Input and output folders ---------------------------------------
# By default ("") the files are in this survey's own folder:
#   inputs:  surveys/<survey folder>/data_input
#   outputs: surveys/<survey folder>/outputs
# To use another folder, give its full path with forward slashes, e.g.
#   input_dir = "D:/STEPS-data/Country-2026/data"
#   output_dir = "D:/STEPS-data/Country-2026/outputs"
# A path that does not start with a drive letter or / is taken as inside
# this survey folder. The output folder is created if it does not exist.
#
# The input folder must hold these files, named after country_iso:
#   <ISO>_data.xlsx                  survey dataset                (required)
#   <ISO>_xls_form.xlsx              XLSForm questionnaire         (required)
#   <ISO>_input_matrix.xlsx          indicator matrix              (required)
#   <ISO>_data_for_comparison.xlsx   previous survey (only for scripts 6 to 8)
input_dir = ""
output_dir = ""

# ---- LLM for draft report text (scripts 4 and 7) --------------------
# use_llm = FALSE writes placeholder text instead of calling the LLM, so the
# whole pipeline runs without an API key (EXAMPLE and the smoke test do this).
# Set it to TRUE for a real survey.
use_llm = FALSE
# Provider and model. llm_provider is one of "groq", "openai", "claude" or
# "gemini". llm_model = "" uses the provider's default model (shown in the
# first column below, current in December 2026); or name a model yourself.
#   llm_provider = "groq";   llm_model = "openai/gpt-oss-120b"
#   llm_provider = "openai"; llm_model = "gpt-6.2-sol"
#   llm_provider = "claude"; llm_model = "claude-opus-5-5"
#   llm_provider = "gemini"; llm_model = "gemini-4-hydrogen"
# Providers retire models over time. Current model names:
#   Groq:   https://console.groq.com/docs/models
#   OpenAI: https://developers.openai.com/api/docs/models
#   Claude: https://platform.claude.com/docs/en/about-claude/models/overview
#   Gemini: https://ai.google.dev/gemini-api/docs/models
llm_provider = "groq"
llm_model = ""
# API key for that provider: your own survey folders are not uploaded by
# git, so you can put the key in llm_api_key there. EXAMPLE IS uploaded by
# git: never put a real key in this file. If llm_api_key is "", the key is
# read from the .Renviron file: the provider's own variable (GROQ_API_KEY,
# OPENAI_API_KEY, ANTHROPIC_API_KEY or GEMINI_API_KEY), else LLM_API_KEY
# (see .Renviron.example).
llm_api_key = ""
llm_base_url = ""             # optional: another address with the same API (e.g. an OpenAI-compatible server, with llm_provider = "openai")
llm_max_retries = 5           # retries after rate limits or server errors
