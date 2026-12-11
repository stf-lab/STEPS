# Clear workspace
rm(list = ls())

########################################
# Which survey to analyse
########################################
# Each survey has its own folder in STEPS_data_analysis/surveys/ holding
# survey_config.R (country, ISO code, years, language, stratifiers ...)
# and its input files. Outputs are written to that folder too.
#
# Leave survey_folder = "" to pick the survey from a list when you run this
# script, or write the folder name, e.g. survey_folder = "Moldova-2026".

survey_folder = ""

# (The smoke test passes the folder name in the STEPS_SURVEY variable instead)
if (!nzchar(survey_folder)) survey_folder = Sys.getenv("STEPS_SURVEY")

########################################
# Set working directory
########################################

# Get the directory of the currently executing script
srcdir = getSrcDirectory(function(){})[1]
if (is.na(srcdir)) srcdir = ""

# Run from a terminal with Rscript: use the script's path
if (srcdir == "") {
  file_arg = sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
  if (length(file_arg) == 1) srcdir = dirname(normalizePath(file_arg))
  rm(file_arg)
}

# If srcdir is still empty, use the active RStudio document's directory
if (srcdir == "") {
  srcdir = dirname(rstudioapi::getActiveDocumentContext()$path)
}

# Move one level up from the current srcdir
parent_dir = dirname(srcdir)

# Set working directory to the parent directory
setwd(parent_dir)

# Clean up temporary variables
rm(srcdir, parent_dir)

# The templates and matrix hold non-ASCII text (e.g. "18–69"); outside a
# UTF-8 locale R mangles it and flextable fails. Windows R 4.2+ is UTF-8.
if (!isTRUE(l10n_info()$`UTF-8`)) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "English_United States.utf8")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_ALL", loc)))) break
  }
  if (!isTRUE(l10n_info()$`UTF-8`)) warning("R is not running in a UTF-8 locale; some outputs may fail.")
  rm(loc)
}

########################################
# Load required packages
########################################

package.list = c(
  'ggplot2','ggtext','dplyr','tidyr','ggpubr','grid','cowplot','officer',
  'flextable','readxl','writexl','purrr','stringr','httr','jsonlite',
  'openxlsx','tidyverse','survey','haven','magrittr','knitr',
  'future.apply','future','patchwork'
)


# Load each package
invisible(lapply(package.list, function(pkg) library(pkg, character.only = TRUE)))

########################################
# Survey options
########################################

options(survey.lonely.psu = "adjust") # Handle lone PSUs
options(survey.adjust.domain.lonely = TRUE) # Adjust for lonely PSUs in domain analyses

########################################
# LLM settings (draft report and comparative report, scripts 4 and 7)
########################################
# Scripts 4 and 7 need an API key to draft report text with an LLM (set
# llm_provider and llm_model in the survey's survey_config.R). Keys go only
# in the file .Renviron in the project folder (next to STEPS.Rproj). Git
# ignores it, so keys never reach the repository. If it is missing, it is
# created here with an empty line per provider: fill in the key you need,
# save, and restart R.
renviron_file = if (file.exists("../STEPS.Rproj")) "../.Renviron" else ".Renviron"
if (!file.exists(renviron_file)) {
  writeLines(c(
    "# API keys for the LLM that drafts report text (scripts 4 and 7).",
    "# Fill in the key for the llm_provider set in your survey's survey_config.R,",
    "# save this file, and restart R. Git ignores this file: keep your keys here only.",
    "# Get keys at:",
    "#   Groq:       https://console.groq.com/keys",
    "#   OpenAI:     https://platform.openai.com/api-keys",
    "#   Claude:     https://platform.claude.com/settings/keys",
    "#   Gemini:     https://aistudio.google.com/apikey",
    "#   OpenRouter: https://openrouter.ai/settings/keys",
    "GROQ_API_KEY=",
    "OPENAI_API_KEY=",
    "ANTHROPIC_API_KEY=",
    "GEMINI_API_KEY=",
    "OPENROUTER_API_KEY="
  ), renviron_file)
  message("Created ", normalizePath(renviron_file), ": put your LLM API key in it and restart R ",
          "(only needed when use_llm = TRUE).")
}
readRenviron(renviron_file)
rm(renviron_file)

########################################
# Survey settings (from surveys/<survey>/survey_config.R)
########################################
# All survey-specific settings live in the survey's survey_config.R:
# country, country_ISO, CVD_ISO, survey_year, previous_survey_year,
# language, report_signf, demog_section_header, stratifiers,
# vars_exempt_77_88, denom_limit, LLM options and input file paths.
# Edit that file, not this script.

source("scripts/functions/load_survey_config.R", local = TRUE)
if (!nzchar(survey_folder)) survey_folder = choose_survey("surveys")
load_survey_config(survey_folder, surveys_dir = "surveys")

########################################
# Parallel computation setup
########################################

#cores_detected = parallel::detectCores()
#analysis_cores = max(1, floor(cores_detected / 2))
#n_workers = ifelse(analysis_cores==1,1,2)                 
#plan(multisession, workers = n_workers)

# Ensure write permissions for temp folder (Windows exception)
#if (.Platform$OS.type != "windows") Sys.chmod("temp", mode = "0777")

########################################
# Analysis Scripts: Usage Instructions
########################################

# This project contains a set of scripts used to process survey data and
# generate outputs such as data books, fact sheets, narratives, infographics,
# and comparative analyses.
#
# IMPORTANT:
# The analysis setup must be completed first, and the data for the current
# survey must be processed before most outputs can be generated.

########################################
# Step 1: Process data for the current survey (REQUIRED)
########################################
# These scripts prepare the analytical dataset for the current survey.
# It must be run before generating any single-survey outputs.
source("scripts/1a_matrix_validation.R", local = TRUE)
source("scripts/1b_data_processing_script.R", local = TRUE)

########################################
# Step 2: Generate single-survey outputs
########################################
# After running Script 1, the following scripts can be run independently.
# Each script produces a different output and does not require the others.

# Data book for the current survey
source("scripts/2_databook_generation.R", local = TRUE)

# Fact sheet for the current survey
source("scripts/3_factsheet_generation.R", local = TRUE)

# Report numbers and narrative text
source("scripts/4_generating_numbers_plus_narrative.R", local = TRUE)

# Data used to produce infographics
source("scripts/5_generating_data_for_infographics.R", local = TRUE)

########################################
# Step 3: Prepare comparative analysis dataset (REQUIRED)
########################################
# This script processes datasets needed for comparative analysis
# across surveys and builds the required comparison matrices.

source("scripts/6_comparative_data_and_matrix_processing.R", local = TRUE)

########################################
# Step 4: Generate comparative outputs
########################################
# After running Script 6, the following scripts can be run independently.

# Comparative analysis for report sections
source("scripts/7_comparative_analysis.R", local = TRUE)

# Comparative fact sheet
source("scripts/8_comparative_factsheet.R", local = TRUE)
