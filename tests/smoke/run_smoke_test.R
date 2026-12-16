############################################################
## SMOKE TEST: run the whole pipeline on the EXAMPLE survey
############################################################
#
# Runs "0_main script.R" on SURVEYS/EXAMPLE (scripts 1a to 8) in a fresh R
# process, with the LLM switched off (placeholder text instead), and checks
# that every step wrote its output. No API key or internet access needed.
#
# From RStudio or the R console (any working directory):
#   source("tests/smoke/run_smoke_test.R")
# or open this file and press Source.
#
# From a terminal, at the repository root:
#   Rscript tests/smoke/run_smoke_test.R [--survey=NAME]
#
# --survey=NAME runs on another survey folder instead of EXAMPLE (from the
# console: set smoke_test_args = "--survey=NAME" first, then source).
# Outputs are written to that survey's outputs/ folder, as a normal run does.

local({
  # Find this file: Rscript passes --file=, source() keeps it as 'ofile'
  this_file = sub("^--file=", "", grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE))
  if (length(this_file) != 1) {
    this_file = NULL
    for (i in rev(seq_len(sys.nframe()))) {
      f = sys.frame(i)$ofile
      if (!is.null(f)) { this_file = f; break }
    }
  }
  if (is.null(this_file) && requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable()) {
    this_file = rstudioapi::getSourceEditorContext()$path
  }
  if (is.null(this_file) || !nzchar(this_file)) {
    stop("Could not tell where run_smoke_test.R is. Use source() with its full path.")
  }
  project_dir = normalizePath(file.path(dirname(normalizePath(this_file)), "..", ".."))
  main_script = file.path(project_dir, "scripts", "0_main script.R")

  from_rscript = length(grep("^--file=", commandArgs(trailingOnly = FALSE))) == 1
  smoke_args = if (from_rscript) {
    commandArgs(trailingOnly = TRUE)
  } else if (exists("smoke_test_args", envir = globalenv())) {
    get("smoke_test_args", envir = globalenv())
  } else {
    character(0)
  }
  survey_arg = grep("^--survey=", smoke_args, value = TRUE)
  survey = if (length(survey_arg) > 0) sub("^--survey=", "", survey_arg[1]) else "EXAMPLE"
  output_dir = file.path(project_dir, "SURVEYS", survey, "outputs")

  # ---- Run the main script in a fresh R process --------------------------
  # Its settings come from the environment: which survey, and no LLM
  old_env = Sys.getenv(c("STEPS_SURVEY", "STEPS_USE_LLM"), unset = NA)
  Sys.setenv(STEPS_SURVEY = survey, STEPS_USE_LLM = "FALSE")
  on.exit({
    for (n in names(old_env)) {
      if (is.na(old_env[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, as.list(old_env[n]))
    }
  }, add = TRUE)

  message("Smoke test: running '0_main script.R' on SURVEYS/", survey, " (LLM off)")
  started = Sys.time() - 1
  rscript = file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  quote_type = if (.Platform$OS.type == "windows") "cmd" else "sh"
  status = system2(rscript, shQuote(main_script, type = quote_type))

  # ---- Check the outputs ---------------------------------------------------
  problems = character(0)
  if (status != 0) problems = c(problems, paste("0_main script.R stopped with an error (exit status", status, ")"))

  outputs = list.files(output_dir, recursive = TRUE)
  fresh = outputs[file.mtime(file.path(output_dir, outputs)) >= started]
  # What each step must write (regular expressions on paths under outputs/)
  expected_outputs = c(
    "1b data processing report"   = "^Data processing report\\.docx$",
    "2 databook"                  = "_Databook_.*\\.docx$",
    "3 fact sheet"                = "_Fact_Sheet_.*\\.docx$",
    "3b report charts (emf)"      = "^charts/emf/fig01_.*\\.emf$",
    "3b report charts (png)"      = "^charts/png/fig01_.*\\.png$",
    "5 combined report"           = "_Combined_Narrative_Report_.*\\.docx$",
    "4 infographic charts"        = "-infographic charts\\.xlsx$",
    "7 comparative sections"      = "^comparative/.*\\.docx$",
    "8 comparative fact sheet"    = "[0-9]_Comparative_Factsheet_.*\\.docx$",
    "8 comparative sheet by sex"  = "_Sex_Comparative_Factsheet_.*\\.docx$"
  )
  for (step in names(expected_outputs)) {
    if (!any(grepl(expected_outputs[[step]], fresh))) {
      problems = c(problems, paste0("step ", step, ": no new file matching ", expected_outputs[[step]]))
    }
  }
  # The infographic data is an intermediate file, in the survey's temp folder
  infographic_data = file.path(project_dir, "SURVEYS", survey, "temp", "data_infographics.xlsx")
  if (!file.exists(infographic_data) || file.mtime(infographic_data) < started) {
    problems = c(problems, "step 4 infographic data: no new temp/data_infographics.xlsx")
  }
  empty = fresh[file.size(file.path(output_dir, fresh)) == 0]
  if (length(empty) > 0) problems = c(problems, paste("empty output files:", paste(empty, collapse = ", ")))

  message("\n==== Smoke test: new files in ", output_dir, " ====")
  message(paste0("  ", fresh, collapse = "\n"))

  if (length(problems) > 0) {
    msg = paste0("SMOKE TEST FAILED:\n  ", paste(problems, collapse = "\n  "))
    if (from_rscript) { message("\n", msg); quit(status = 1, save = "no") }
    stop(msg, call. = FALSE)
  }
  message("\nSMOKE TEST PASSED: ", length(fresh), " output files.")
})
