# Clear workspace
rm(list = ls())

########################################
# Which survey to analyse
########################################
# Each survey has its own folder in surveys/ holding survey_config.R
# (country, ISO code, years, language, stratifiers ...) and its input
# files (data_input/). Final outputs go to its outputs/ folder, and every
# intermediate file to its temp/ folder.
#
# Leave survey_folder = "" to pick the survey from a list when you run this
# script, or write the folder name, e.g. survey_folder = "Country-2026".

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
  'future.apply','future','patchwork','devEMF','pdftools','magick'
)


# Install any package that is missing (first run, or after new packages
# were added to the list), then load each package
missing_packages = setdiff(package.list, rownames(installed.packages()))
if (length(missing_packages) > 0) {
  message("Installing missing packages: ", paste(missing_packages, collapse = ", "))
  install.packages(missing_packages)
}
rm(missing_packages)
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
# created here as a copy of .Renviron.example: paste the key of the
# provider chosen in survey_config.R after LLM_API_KEY=, save, and restart R.
renviron_file = if (file.exists("../STEPS.Rproj")) "../.Renviron" else ".Renviron"
if (!file.exists(renviron_file)) {
  file.copy(file.path(dirname(renviron_file), ".Renviron.example"), renviron_file)
  message("Created ", normalizePath(renviron_file), ": put your LLM API key in it and restart R ",
          "(only needed when use_llm = TRUE).")
}
if (file.exists(renviron_file)) readRenviron(renviron_file)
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
# After running Script 1, the following scripts can be run independently,
# except that script 4 uses the charts from 3b and the infographic pages
# from 5 (it runs 3b itself if needed; without 5 it has no infographic pages).

# Data book for the current survey
source("scripts/2_databook_generation.R", local = TRUE)

# Fact sheet for the current survey
source("scripts/3_factsheet_generation.R", local = TRUE)

# Numbered charts (EMF) of the key fact sheet indicators, for the report
source("scripts/3b_report_charts.R", local = TRUE)

# Data used to produce infographics, and the infographics as A4 pages
# (run before script 4, so the report can start each section with one)
source("scripts/5_generating_data_for_infographics.R", local = TRUE)

# Report numbers and narrative text, with the charts and infographic pages
source("scripts/4_generating_numbers_plus_narrative.R", local = TRUE)

########################################
# Steps 3 and 4: Comparison with the previous survey (scripts 6 to 8)
########################################
# These run only when the previous survey's data is in the survey's
# data_input folder, named <ISO>_data_for_comparison.xlsx (e.g.
# TON_data_for_comparison.xlsx), or the name set in comparison_file in
# survey_config.R. previous_survey_year in survey_config.R must be that
# survey's year. Without the file the comparison is skipped.

if (run_comparison) {

  # Step 3: process the previous survey's data and build the comparison
  # matrices (indicators found in both surveys)
  source("scripts/6_comparative_data_and_matrix_processing.R", local = TRUE)

  # Step 4: comparative outputs (both need script 6)
  # Comparative report sections (outputs/comparative/)
  source("scripts/7_comparative_analysis.R", local = TRUE)

  # Comparative fact sheets
  source("scripts/8_comparative_factsheet.R", local = TRUE)

} else {
  message("Comparison skipped (scripts 6 to 8): ", basename(input_comparison_file),
          " is not in ", input_dir, ". To compare with the previous survey, put its ",
          "data there under that name and set previous_survey_year in survey_config.R.")
}
