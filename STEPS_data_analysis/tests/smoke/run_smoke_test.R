############################################################
## SMOKE TEST: run the whole pipeline end to end
############################################################
#
# Runs scripts 1a to 8 on a small synthetic dataset and checks that each
# step finishes and writes its outputs. LLM calls (scripts 4 and 7) are
# replaced by a stub that returns placeholder text, so no API key or
# network access is needed.
#
# From RStudio or the R console (any working directory):
#   source("STEPS_data_analysis/tests/smoke/run_smoke_test.R")
# or open this file and press Source. To pass options, set them first:
#   smoke_test_args = c("--only=3,4", "--keep")
#   source("STEPS_data_analysis/tests/smoke/run_smoke_test.R")
#
# From a terminal, at the repository root:
#   Rscript STEPS_data_analysis/tests/smoke/run_smoke_test.R [options]
#
# Options:
#   --only=3,4       run only these steps (plus 1a and 1b, which every step
#                    needs, and 6 before 7 or 8), for quicker debugging
#   --keep           keep the temporary working folder and print its path;
#                    on a failure, also save the workspace there for debugging
#   --data-dir=PATH  folder holding the four ISO_*.xlsx inputs, e.g.
#                    STEPS_data_analysis/surveys/EXAMPLE/data_input
#                    (default: tests/smoke/fixtures, the synthetic data)
#
# The pipeline (smoke_pipeline.R) always runs in a fresh R process, in a
# temporary copy of the project: your R session, its variables, and the
# repository's surveys/ folders are left untouched.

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
  pipeline = file.path(dirname(normalizePath(this_file)), "smoke_pipeline.R")

  from_rscript = length(grep("^--file=", commandArgs(trailingOnly = FALSE))) == 1
  smoke_args = if (from_rscript) {
    commandArgs(trailingOnly = TRUE)
  } else if (exists("smoke_test_args", envir = globalenv())) {
    get("smoke_test_args", envir = globalenv())
  } else {
    character(0)
  }

  # Run the pipeline in a fresh R process
  if (requireNamespace("callr", quietly = TRUE)) {
    # Streams the output live, also in RStudio's console
    status = callr::rscript(pipeline, cmdargs = smoke_args, show = TRUE,
                            fail_on_status = FALSE, wd = getwd(), color = FALSE)$status
  } else {
    rscript = file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
    quote_type = if (.Platform$OS.type == "windows") "cmd" else "sh"
    status = system2(rscript, c(shQuote(pipeline, type = quote_type), smoke_args))
  }

  if (from_rscript) {
    quit(status = status, save = "no")
  } else if (status != 0) {
    stop("Smoke test FAILED (see the messages above).", call. = FALSE)
  } else {
    message("Smoke test passed.")
  }
})
