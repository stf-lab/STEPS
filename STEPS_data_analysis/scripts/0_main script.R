# Clear workspace
rm(list = ls())

########################################
# Which survey to analyse
########################################
# Each survey has its own folder in STEPS_data_analysis/surveys/ holding
# survey_config.yml (country, ISO code, years, language, stratifiers ...)
# and its input files. Outputs are written to that folder too.
#
# Leave survey_folder = "" to pick the survey from a list when you run this
# script, or write the folder name, e.g. survey_folder = "Moldova-2026".

survey_folder = ""

########################################
# Set working directory
########################################

# Get the directory of the currently executing script
srcdir = getSrcDirectory(function(){})[1]

# If srcdir is empty, use the active RStudio document's directory
if (srcdir == "") {
  srcdir = dirname(rstudioapi::getActiveDocumentContext()$path)
}

# Move one level up from the current srcdir
parent_dir = dirname(srcdir)

# Set working directory to the parent directory
setwd(parent_dir)

# Clean up temporary variables
rm(srcdir, parent_dir)

########################################
# Load required packages
########################################

package.list = c(
  'ggplot2','ggtext','dplyr','tidyr','ggimage','ggpubr','grid','cowplot','officer',
  'flextable','readxl','writexl','purrr','stringr','httr','jsonlite',
  'openxlsx','tidyverse','survey','haven','polyglotr','magrittr','knitr','docxtractr',
  'future.apply','future','patchwork','yaml'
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
# Scripts 4 and 7 need an API key to draft report text with an LLM.
# Do NOT paste the key into this script. Instead, create a file called
# .Renviron in the project folder (next to STEPS.Rproj) containing the line
#   LLM_API_KEY=your-key-here
# (copy .Renviron.example to get started). .Renviron is ignored by git, so the
# key stays out of the repository. It is read here:
for (renviron_file in c("../.Renviron", ".Renviron")) {
  if (file.exists(renviron_file)) readRenviron(renviron_file)
}
rm(renviron_file)

########################################
# Survey settings (from surveys/<survey>/survey_config.yml)
########################################
# All survey-specific settings live in the survey's survey_config.yml:
# country, country_ISO, CVD_ISO, survey_year, previous_survey_year,
# language, report_signf, demog_section_header, stratifiers,
# vars_exempt_77_88, denom_limit, LLM options and input file paths.
# Edit that file, not this script.

source("scripts/functions/survey_config.R", local = TRUE)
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
