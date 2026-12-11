# Survey settings for the smoke test (see surveys/EXAMPLE/survey_config.R
# for what each setting means). The smoke test copies this file and the
# input files into a temporary surveys/SMOKE/ folder.
country = "SYNTHETICA"
country_iso = "ISO"           # input files are named ISO_*.xlsx
cvd_iso = "KEN"               # any country in the CVD risk reference data
survey_year = 2026
previous_survey_year = 2017
language = "english"
report_significance = "Yes"
demographics_section_header = "Demographics"
min_denominator = 100
column_stratifier = c("sex")
row_stratifiers = c("agerange")
row_stratifier_titles = c("Age group (years)")
vars_exempt_77_88 = c()
llm_provider = "groq"
llm_max_retries = 0
