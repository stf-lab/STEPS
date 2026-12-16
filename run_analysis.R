#==========================================================================
#  STEPS ANALYSIS: START HERE
#==========================================================================
#  BEFORE YOU RUN, for a new survey:
#    1. CREATE THE SURVEY FOLDER: copy SURVEYS/EXAMPLE and rename the copy,
#       e.g. SURVEYS/Country-2026
#    2. PUT THE SURVEY'S FILES in its data_input/ folder (replace ISO in
#       each file name with the country's ISO code, e.g. TON_data.xlsx)
#    3. FILL IN data_input/survey_config.R (country, ISO code, years, LLM ...)
#  Then click Source and pick the survey folder from the list.
#==========================================================================
#
# This file runs scripts/0_main script.R, which asks which survey folder to
# analyse and then runs every step.

# Show the same reminder in the console (red in RStudio) and wait for Enter
message(paste(
  "",
  "BEFORE YOU RUN, for a new survey:",
  "  1. Create the survey folder: copy SURVEYS/EXAMPLE and rename it (e.g. SURVEYS/Country-2026)",
  "  2. Put the survey's files in its data_input/ folder (ISO in file names = country code)",
  "  3. Fill in data_input/survey_config.R",
  "  4. For AI report drafting: set use_llm = TRUE in survey_config.R and put your key in .Renviron (LLM_API_KEY=...), then restart R",
  "", sep = "\n"))

if (interactive()) invisible(readline("Press Enter to continue, or Esc to stop: "))

# Run from the repository folder (where this file is)
if (!file.exists("scripts/0_main script.R")) {
  this_file = sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
  if (length(this_file) == 1) setwd(dirname(normalizePath(this_file)))
  rm(this_file)
}

source("scripts/0_main script.R", keep.source = TRUE, encoding = "UTF-8")
