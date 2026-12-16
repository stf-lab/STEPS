# Clear workspace
rm(list = ls())

########################################
# Setup 1: Choose the survey to analyse
########################################
# Each survey has its own folder in SURVEYS/ holding survey_config.R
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
# Setup 2: Set the working directory and text encoding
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
# Setup 3: Install and load the R packages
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

# Report font (Noto Sans, used in the Word report and the charts): a
# reminder is printed if it is not installed. Until it is installed, the
# report and charts use Calibri. (Design settings:
# scripts/functions/report_design.R)
source("scripts/functions/report_design.R", local = TRUE)
check_report_font()

########################################
# Setup 4: Survey design options
########################################

options(survey.lonely.psu = "adjust") # Handle lone PSUs
options(survey.adjust.domain.lonely = TRUE) # Adjust for lonely PSUs in domain analyses

########################################
# Setup 5: Load the LLM API key (for report text, steps 5 and 7)
########################################
# Scripts 5 and 7 need an API key to draft report text with an LLM (set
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
# Setup 6: Load the survey settings (data_input/survey_config.R)
########################################
# All survey-specific settings live in the survey's survey_config.R:
# country, country_ISO, CVD_ISO, survey_year, previous_survey_year,
# language, report_signf, demog_section_header, stratifiers,
# vars_exempt_77_88, denom_limit, LLM options and input file paths.
# Edit that file, not this script.

source("scripts/functions/load_survey_config.R", local = TRUE)
if (!nzchar(survey_folder)) survey_folder = choose_survey("SURVEYS")
load_survey_config(survey_folder, surveys_dir = "SURVEYS")

########################################
# Setup 7: Parallel computation (switched off)
########################################

#cores_detected = parallel::detectCores()
#analysis_cores = max(1, floor(cores_detected / 2))
#n_workers = ifelse(analysis_cores==1,1,2)                 
#plan(multisession, workers = n_workers)

# Ensure write permissions for temp folder (Windows exception)
#if (.Platform$OS.type != "windows") Sys.chmod("temp", mode = "0777")

# The steps below run in order. Steps 1a and 1b must always run first;
# to skip an output, put # in front of its source(...) line.

########################################
# Step 1a: Check the indicator matrix for errors (REQUIRED)
########################################
source("scripts/1a_matrix_validation.R", local = TRUE)

########################################
# Step 1b: Process the survey data (REQUIRED)
########################################
# Prepares the analysis dataset used by every step below
source("scripts/1b_data_processing_script.R", local = TRUE)

########################################
# Step 2: Data book
########################################
source("scripts/2_databook_generation.R", local = TRUE)

########################################
# Step 3: Fact sheet
########################################
source("scripts/3_factsheet_generation.R", local = TRUE)

########################################
# Step 3b: Numbered charts for the report (EMF)
########################################
source("scripts/3b_report_charts.R", local = TRUE)

########################################
# Step 4: Infographic data and A4 infographic pages
########################################
source("scripts/4_generating_data_for_infographics.R", local = TRUE)

########################################
# Step 5: Report with numbers, narrative text, charts and infographics
########################################
# Uses the charts from step 3b (runs 3b itself if needed) and the
# infographic pages from step 4
source("scripts/5_generating_numbers_plus_narrative.R", local = TRUE)

########################################
# Steps 6 to 8: Comparison with the previous survey (optional)
########################################
# These run only when the previous survey's data is in the survey's
# data_input folder, under the name set in data_for_comparison in
# survey_config.R (default "data_for_comparison.xlsx"). previous_survey_year
# in survey_config.R must be that survey's year. Without the file the comparison is skipped.

if (run_comparison) {

  ########################################
  # Step 6: Prepare the previous survey's data and comparison matrices
  ########################################
  # (indicators found in both surveys)
  source("scripts/6_comparative_data_and_matrix_processing.R", local = TRUE)

  ########################################
  # Step 7: Comparative report sections (outputs/comparative/)
  ########################################
  source("scripts/7_comparative_analysis.R", local = TRUE)

  ########################################
  # Step 8: Comparative fact sheets
  ########################################
  source("scripts/8_comparative_factsheet.R", local = TRUE)

} else {
  message("Comparison skipped (scripts 6 to 8): ", basename(input_comparison_file),
          " is not in ", input_dir, ". To compare with the previous survey, put its ",
          "data there under that name and set previous_survey_year in survey_config.R.")
}
