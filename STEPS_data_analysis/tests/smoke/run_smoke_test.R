############################################################
## SMOKE TEST: run the whole pipeline end to end
############################################################
#
# Runs scripts 1a to 8 on a small synthetic dataset and checks that each
# step finishes and writes its outputs. LLM calls (scripts 4 and 7) are
# replaced by a stub that returns placeholder text, so no API key or
# network access is needed.
#
# Usage, from the repository root:
#   Rscript STEPS_data_analysis/tests/smoke/run_smoke_test.R
#
# Options:
#   --data-dir=PATH  folder holding the four ISO_*.xlsx inputs
#                    (default: tests/smoke/fixtures, the synthetic data)
#   --keep           keep the temporary working folder and print its path;
#                    on a failure, also save the workspace there for debugging
#   --only=3,4       run only these steps (plus 1a and 1b, which every step
#                    needs, and 6 before 7 or 8), for quicker debugging
#
# The pipeline runs in a temporary copy of the project, so nothing in the
# repository (outputs/, data_input/) is touched.
#
# The settings below mirror "0_main script.R". If you add a setting there
# that the step scripts read, add it here too.

########################################
# Locate the project
########################################

args = commandArgs(trailingOnly = FALSE)
script_path = sub("^--file=", "", grep("^--file=", args, value = TRUE))
if (length(script_path) != 1) stop("Run this file with Rscript.")
smoke_dir = normalizePath(dirname(script_path))
project_dir = normalizePath(file.path(smoke_dir, "..", ".."))

user_args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default) {
  hit = grep(paste0("^--", name, "="), user_args, value = TRUE)
  if (length(hit) == 0) default else sub(paste0("^--", name, "="), "", hit[1])
}
data_dir = normalizePath(arg_value("data-dir", file.path(smoke_dir, "fixtures")))
keep_workdir = "--keep" %in% user_args

# The templates and matrix hold non-ASCII text (e.g. "18–69"); in a non-UTF-8
# locale R mangles it and flextable fails, so insist on UTF-8.
if (!isTRUE(l10n_info()$`UTF-8`)) {
  for (loc in c("C.UTF-8", "en_US.UTF-8", "English_United States.utf8")) {
    if (nzchar(suppressWarnings(Sys.setlocale("LC_ALL", loc)))) break
  }
  if (!isTRUE(l10n_info()$`UTF-8`)) stop("The smoke test needs a UTF-8 locale (e.g. LANG=C.UTF-8).")
}

########################################
# Build a throwaway copy of the project
########################################

# Under the system temp folder (not tempdir(), which R deletes on exit)
workdir = file.path(dirname(tempdir()), "steps_smoke")
unlink(workdir, recursive = TRUE)
dir.create(file.path(workdir, "data_input"), recursive = TRUE)
invisible(file.copy(file.path(project_dir, c("scripts", "templates")), workdir, recursive = TRUE))
input_files = c("ISO_data.xlsx", "ISO_data_for_comparison.xlsx",
                "ISO_input_matrix.xlsx", "ISO_xls_form.xlsx")
missing_inputs = input_files[!file.exists(file.path(data_dir, input_files))]
if (length(missing_inputs) > 0) {
  stop("Missing input files in ", data_dir, ": ", paste(missing_inputs, collapse = ", "))
}
invisible(file.copy(file.path(data_dir, input_files), file.path(workdir, "data_input")))
dir.create(file.path(workdir, "outputs", "report sections"), recursive = TRUE)
setwd(workdir)

message("Smoke test: project ", project_dir)
message("Smoke test: inputs  ", data_dir)
message("Smoke test: workdir ", workdir)

########################################
# Packages (those the step scripts use; see 0_main script.R)
########################################

package.list = c(
  'ggplot2','ggtext','dplyr','tidyr','ggpubr','grid','cowplot','officer',
  'flextable','readxl','writexl','purrr','stringr','httr','jsonlite',
  'openxlsx','tidyverse','survey','haven','magrittr','knitr',
  'future.apply','future','patchwork'
)
invisible(lapply(package.list, function(pkg) {
  suppressPackageStartupMessages(library(pkg, character.only = TRUE))
}))

options(survey.lonely.psu = "adjust")
options(survey.adjust.domain.lonely = TRUE)

########################################
# Settings (mirror 0_main script.R)
########################################

# No key: the LLM stub below stands in for the provider
Sys.setenv(LLM_API_KEY = "", API_KEY = "")
llm_provider = "groq"
llm_base_url = ""
llm_model = ""
llm_max_retries = 0

survey_year = 2026
previous_survey_year = 2017
country = "SYNTHETICA"
report_signf = 'Yes'
demog_section_header = 'Demographics'
language = 'english'

country_ISO = 'ISO'   # input files are named ISO_*.xlsx
CVD_ISO = 'KEN'       # any country in the CVD risk reference data
ISO_existence = CVD_ISO %in% unique(read_dta('scripts/functions/risk_ref_data.dta')$ccode)
stopifnot(ISO_existence)

col_strat_variable = c('sex')
row_strat_variables = c('agerange')
row_strat_variable_titles = c("Age group (years)")
vars_exempt_77_88 = c('')

denom_limit = 100

########################################
# LLM stub
########################################

llm_calls = 0
install_llm_stub = function(env) {
  env$llm_wrapper_connect = function(prompt_text, ...) {
    llm_calls <<- llm_calls + 1
    stopifnot(is.character(prompt_text), length(prompt_text) == 1, nzchar(prompt_text))
    "Placeholder narrative text written by the smoke test LLM stub."
  }
  env$selected_model = "smoke-test-stub"
  env$llm_key_available = TRUE
}

########################################
# Run the steps
########################################

steps = c(
  "1a_matrix_validation.R",
  "1b_data_processing_script.R",
  "2_databook_generation.R",
  "3_factsheet_generation.R",
  "4_generating_numbers_plus_narrative.R",
  "5_generating_data_for_infographics.R",
  "6_comparative_data_and_matrix_processing.R",
  "7_comparative_analysis.R",
  "8_comparative_factsheet.R"
)

only = arg_value("only", "")
if (nzchar(only)) {
  wanted = trimws(strsplit(only, ",")[[1]])
  if (any(c("7", "8") %in% wanted)) wanted = c(wanted, "6")
  steps = steps[sub("_.*", "", steps) %in% c("1a", "1b", wanted)]
}

pipeline_env = environment()
timings = c()
for (step in steps) {
  message("\n==== Smoke test: running ", step, " ====")
  started = Sys.time()
  # Sourced into this environment with local = TRUE, as 0_main script.R does
  ok = tryCatch({
    withCallingHandlers(
      source(file.path("scripts", step), local = pipeline_env),
      error = function(e) {
        calls = vapply(sys.calls(), function(cl) paste(deparse(cl, nlines = 1), collapse = ""), "")
        calls = calls[!grepl("^(withCallingHandlers|tryCatch|source|eval|doTryCatch|tryCatchList|tryCatchOne|withVisible|\\.handleSimpleError|h\\()", calls)]
        message("\nSMOKE TEST FAILED in ", step, ":\n  ", conditionMessage(e),
                "\nCall stack (innermost last):\n  ", paste(tail(calls, 8), collapse = "\n  "))
      }
    )
    TRUE
  }, error = function(e) FALSE)
  timings[step] = as.numeric(difftime(Sys.time(), started, units = "secs"))
  if (!ok) {
    if (keep_workdir) {
      save(list = ls(pipeline_env, all.names = TRUE), envir = pipeline_env,
           file = file.path(workdir, "failure_workspace.RData"))
      message("Workspace at the failure saved to ", file.path(workdir, "failure_workspace.RData"))
    }
    quit(status = 1)
  }
  # analysis_functions.R (sourced by 1b) defines the real LLM wrapper; swap it out
  if (step == "1b_data_processing_script.R") install_llm_stub(pipeline_env)
}

########################################
# Check the outputs
########################################

outputs = list.files("outputs", recursive = TRUE)
message("\n==== Smoke test: outputs ====")
message(paste0("  ", outputs, collapse = "\n"))

# What each step must write (regular expressions on paths under outputs/)
expected_outputs = list(
  "1b_data_processing_script.R"                = "^Data processing report\\.docx$",
  "2_databook_generation.R"                    = "^ISO-2026_Databook_.*\\.docx$",
  "3_factsheet_generation.R"                   = "^ISO-2026_Fact_Sheet_.*\\.docx$",
  "4_generating_numbers_plus_narrative.R"      = c("^report sections/1_section_file\\.docx$",
                                                   "^ISO-2026_Combined_Narrative_Report_.*\\.docx$"),
  "5_generating_data_for_infographics.R"       = c("^data_fromR\\.xlsx$",
                                                   "^ISO-2026-infographic charts\\.xlsx$"),
  "7_comparative_analysis.R"                   = "^comparative/Tobacco use\\.docx$",
  "8_comparative_factsheet.R"                  = c("^ISO-2026_Comparative_Factsheet_.*\\.docx$",
                                                   "^ISO-2026_Sex_Comparative_Factsheet_.*\\.docx$")
)
problems = character(0)
for (step in intersect(names(expected_outputs), steps)) {
  for (pattern in expected_outputs[[step]]) {
    if (!any(grepl(pattern, outputs))) {
      problems = c(problems, paste0(step, " wrote no file matching ", pattern))
    }
  }
}
empty = outputs[file.size(file.path("outputs", outputs)) == 0]
if (length(empty) > 0) problems = c(problems, paste("empty output files:", paste(empty, collapse = ", ")))
llm_steps = c("4_generating_numbers_plus_narrative.R", "7_comparative_analysis.R")
if (any(llm_steps %in% steps) && llm_calls == 0) problems = c(problems, "the LLM stub was never called (scripts 4 and 7 should call it)")

message("\n==== Smoke test: step timings (seconds) ====")
message(paste0("  ", format(names(timings)), "  ", sprintf("%6.1f", timings), collapse = "\n"))
message("  LLM stub calls: ", llm_calls)

setwd(project_dir)
if (keep_workdir) message("\nOutputs kept in ", workdir) else unlink(workdir, recursive = TRUE)

if (length(problems) > 0) {
  message("\nSMOKE TEST FAILED:\n  ", paste(problems, collapse = "\n  "))
  quit(status = 1)
}
message("\nSMOKE TEST PASSED: ", length(steps), " steps, ", length(outputs), " output files.")
