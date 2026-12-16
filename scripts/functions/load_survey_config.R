############################################################
## SURVEY SETTINGS: read a survey's survey_config.R
############################################################
#
# Every survey has its own folder under SURVEYS/, for example
#
#   SURVEYS/Country-2026/
#     data_input/          <- the survey's input files (ISO_data.xlsx etc.)
#       survey_config.R    <- country, ISO code, years, language, stratifiers ...
#                             (survey_config.R directly in the survey folder,
#                             as in older survey folders, also works)
#     outputs/             <- created by the scripts: final outputs only
#                             (databook, fact sheet, report ...) and the
#                             picture folders figures/ and infographics/
#     temp/                <- created by the scripts: every intermediate file
#                             (databook parts, report sections, plots ...)
#
# Input files are found in data_input/ by their names:
#   <ISO>_data.xlsx, <ISO>_xls_form.xlsx, <ISO>_input_matrix.xlsx and,
#   only for the comparison (scripts 6 to 8), the previous survey's data:
#   the file named in data_for_comparison (default data_for_comparison.xlsx)
#
# load_survey_config() reads survey_config.R, checks it, and sets the
# variables the step scripts use (country, country_ISO, survey_year,
# input_data_file, output_dir, ...). Nothing survey-specific is written in
# the scripts themselves.
#
# Used by "0_main script.R".

# Where a survey's settings file is: data_input/survey_config.R, or else
# survey_config.R directly in the survey folder (older layout)
survey_config_file = function(survey_dir) {
  vapply(survey_dir, function(d) {
    in_data_input = file.path(d, "data_input", "survey_config.R")
    if (file.exists(in_data_input)) in_data_input else file.path(d, "survey_config.R")
  }, character(1), USE.NAMES = FALSE)
}

# List the survey folders (those that hold a survey_config.R)
list_surveys = function(surveys_dir = "SURVEYS") {
  if (!dir.exists(surveys_dir)) {
    stop("Cannot find the folder ", normalizePath(surveys_dir, mustWork = FALSE),
         ". Survey folders go in SURVEYS/ (capitals) in the project folder: rename the old ",
         "surveys/ folder to SURVEYS/, or copy SURVEYS/EXAMPLE there from GitHub.", call. = FALSE)
  }
  folders = list.dirs(surveys_dir, full.names = FALSE, recursive = FALSE)
  if (length(folders) == 0) return(character(0))
  folders[file.exists(survey_config_file(file.path(surveys_dir, folders)))]
}

# Ask which survey to analyse (used when survey_folder is left empty in the main script)
choose_survey = function(surveys_dir = "SURVEYS") {
  surveys = list_surveys(surveys_dir)
  if (length(surveys) == 0) {
    stop("No survey folders found in ", normalizePath(surveys_dir, mustWork = FALSE),
         ". Copy SURVEYS/EXAMPLE to a new folder (e.g. SURVEYS/Country-2026) and edit its data_input/survey_config.R.",
         call. = FALSE)
  }
  if (length(surveys) == 1) {
    message("Using the only survey folder: ", surveys)
    return(surveys)
  }
  if (!interactive()) {
    stop("Say which survey to analyse: set survey_folder in '0_main script.R'.\n",
         "Survey folders: ", paste(surveys, collapse = ", "), call. = FALSE)
  }
  pick = utils::menu(surveys, title = "Which survey do you want to analyse?")
  if (pick == 0) stop("No survey chosen.", call. = FALSE)
  surveys[pick]
}

load_survey_config = function(survey, surveys_dir = "SURVEYS", envir = parent.frame()) {
  survey_dir = file.path(surveys_dir, survey)
  config_file = survey_config_file(survey_dir)
  if (!file.exists(config_file)) {
    stop("Cannot find ", normalizePath(config_file, mustWork = FALSE), ".\n",
         "Survey folders available: ", paste(list_surveys(surveys_dir), collapse = ", "),
         call. = FALSE)
  }
  # Run the settings file in its own environment, so it only sets values
  # and cannot change anything in the analysis session
  cfg_env = new.env(parent = baseenv())
  tryCatch(sys.source(config_file, envir = cfg_env, keep.source = FALSE),
           error = function(e) stop("Error in ", config_file, ":\n  ", conditionMessage(e),
                                    "\nCheck for a missing quote, comma or bracket.", call. = FALSE))
  cfg = as.list(cfg_env)
  problems = character(0)

  # ---- helpers -------------------------------------------------------------
  value = function(key, default = NULL) {
    v = cfg[[key]]
    if (is.null(v) || (length(v) == 1 && is.na(v))) default else v
  }
  required_text = function(key) {
    v = value(key)
    if (is.null(v) || !nzchar(trimws(as.character(v[1])))) {
      problems <<- c(problems, paste0(key, ": missing"))
      return(NA_character_)
    }
    trimws(as.character(v[1]))
  }
  required_number = function(key) {
    v = suppressWarnings(as.numeric(value(key)))
    if (length(v) != 1 || is.na(v)) {
      problems <<- c(problems, paste0(key, ": must be a number"))
      return(NA_real_)
    }
    v
  }
  text_list = function(key, default) {
    v = value(key, default)
    as.character(unlist(v))
  }
  # Accept "Yes"/"No" as well as TRUE/FALSE
  yes_no = function(key, default) {
    v = value(key, default)
    if (is.logical(v)) return(if (isTRUE(v)) "Yes" else "No")
    v = tolower(trimws(as.character(v)))
    if (v %in% c("yes", "true")) return("Yes")
    if (v %in% c("no", "false")) return("No")
    problems <<- c(problems, paste0(key, ": must be Yes or No"))
    "Yes"
  }
  path_in_survey = function(file) {
    # Relative paths are inside the survey folder; absolute paths are used as they are
    file = path.expand(gsub("\\\\", "/", file))
    if (grepl("^([A-Za-z]:)?/", file)) file else file.path(survey_dir, file)
  }

  # ---- survey and country --------------------------------------------------
  s = list()
  s$country = required_text("country")
  s$country_ISO = required_text("country_iso")
  s$CVD_ISO = toupper(as.character(value("cvd_iso", "")))
  if (!nzchar(s$CVD_ISO)) s$CVD_ISO = toupper(s$country_ISO)
  s$survey_year = required_number("survey_year")
  s$previous_survey_year = suppressWarnings(as.numeric(value("previous_survey_year", NA)))

  languages = c("english", "french", "arabic", "spanish", "russian", "other")
  s$language = tolower(trimws(as.character(value("language", "english"))))
  if (!s$language %in% languages) {
    problems = c(problems, paste0("language: must be one of ", paste(languages, collapse = ", ")))
  }
  if (s$language == "other") s$language = "specify"   # the matrix column for other languages

  # ---- report settings -----------------------------------------------------
  s$report_signf = yes_no("report_significance", "Yes")
  s$demog_section_header = as.character(value("demographics_section_header", "Demographics"))
  s$denom_limit = suppressWarnings(as.numeric(value("min_denominator", 100)))
  # Title on the report's cover page; "" = "<country> STEPS Survey <year>"
  s$report_title = trimws(as.character(value("report_title", "")))[1]
  if (is.na(s$report_title)) s$report_title = ""
  if (is.na(s$denom_limit)) problems = c(problems, "min_denominator: must be a number")

  # ---- stratifiers ---------------------------------------------------------
  s$col_strat_variable = text_list("column_stratifier", "sex")
  s$row_strat_variables = text_list("row_stratifiers", "agerange")
  s$row_strat_variable_titles = text_list("row_stratifier_titles", "Age group (years)")
  if (length(s$row_strat_variables) != length(s$row_strat_variable_titles)) {
    problems = c(problems, "row_stratifiers and row_stratifier_titles must have the same number of entries")
  }
  s$vars_exempt_77_88 = text_list("vars_exempt_77_88", character(0))
  if (length(s$vars_exempt_77_88) == 0) s$vars_exempt_77_88 = c("")

  # ---- LLM (scripts 5 and 7) -----------------------------------------------
  s$use_llm = value("use_llm", TRUE)
  if (!is.logical(s$use_llm) || length(s$use_llm) != 1 || is.na(s$use_llm)) {
    problems = c(problems, "use_llm: must be TRUE or FALSE")
  }
  # The smoke test switches the LLM off without editing the file
  if (nzchar(Sys.getenv("STEPS_USE_LLM"))) s$use_llm = toupper(Sys.getenv("STEPS_USE_LLM")) %in% c("TRUE", "YES", "1")
  # API keys live only in .Renviron. An older survey_config.R may still set
  # llm_api_key: it is ignored, so say so.
  if (any(nzchar(trimws(as.character(value("llm_api_key", "")))))) {
    warning("llm_api_key in ", survey, "/survey_config.R is no longer used: delete that line and put ",
            "the key in the .Renviron file in the project folder (see README.md).", call. = FALSE)
  }
  s$llm_provider = as.character(value("llm_provider", "groq"))
  if (length(s$llm_provider) != 1 ||
      !tolower(trimws(s$llm_provider)) %in% c("groq", "openai", "claude", "anthropic", "gemini", "google", "openrouter")) {
    problems = c(problems, 'llm_provider: must be "groq", "openai", "claude", "gemini" or "openrouter"')
  }
  s$llm_model = as.character(value("llm_model", ""))
  s$llm_max_retries = suppressWarnings(as.numeric(value("llm_max_retries", 5)))
  if (is.na(s$llm_max_retries)) problems = c(problems, "llm_max_retries: must be a number")

  # ---- input and output folders: always inside the survey folder ----------
  for (key in intersect(c("input_dir", "output_dir"), names(cfg))) {
    message("Note: ", key, " in survey_config.R is no longer used (inputs are always in ",
            "data_input/ and outputs in outputs/ of the survey folder); you can delete that line.")
  }
  s$input_dir = path_in_survey("data_input")
  s$output_dir = path_in_survey("outputs")

  # ---- input files (found in input_dir by their names) ---------------------
  iso = s$country_ISO
  s$input_data_file = file.path(s$input_dir, paste0(iso, "_data.xlsx"))
  s$input_xls_form_file = file.path(s$input_dir, paste0(iso, "_xls_form.xlsx"))
  s$input_matrix_file = file.path(s$input_dir, paste0(iso, "_input_matrix.xlsx"))
  if (!dir.exists(s$input_dir)) {
    problems = c(problems, paste0("input_dir: folder not found: ", s$input_dir))
  } else {
    missing = c(s$input_data_file, s$input_xls_form_file, s$input_matrix_file)
    missing = missing[!file.exists(missing)]
    if (length(missing) > 0) {
      problems = c(problems, paste0(
        "input files not found in ", s$input_dir, ": ", paste(basename(missing), collapse = ", "),
        " (the names must start with country_iso, '", iso, "')"))
    }
  }

  # ---- comparison with the previous survey (scripts 6 to 8) ---------------
  # data_for_comparison names the previous survey's data file in data_input/
  # (default "data_for_comparison.xlsx"). Scripts 6 to 8 run only when that
  # file is there.
  comparison_file = trimws(as.character(value("data_for_comparison", "data_for_comparison.xlsx")))[1]
  if (is.na(comparison_file) || !nzchar(comparison_file)) comparison_file = "data_for_comparison.xlsx"
  s$input_comparison_file = if (grepl("^([A-Za-z]:)?[/\\\\]", comparison_file)) comparison_file else
    file.path(s$input_dir, comparison_file)
  # Older survey folders used the name <ISO>_data_for_comparison.xlsx: still accept it
  old_name = file.path(s$input_dir, paste0(iso, "_data_for_comparison.xlsx"))
  if (!file.exists(s$input_comparison_file) && file.exists(old_name)) {
    message("Note: using ", basename(old_name), " as comparison data. Rename it to ",
            comparison_file, " or set data_for_comparison = \"", basename(old_name), "\" in survey_config.R.")
    s$input_comparison_file = old_name
  }
  s$run_comparison = file.exists(s$input_comparison_file)
  if (s$run_comparison && is.na(s$previous_survey_year)) {
    problems = c(problems, paste0("previous_survey_year: must be a number (the year of ",
                                  basename(s$input_comparison_file), ")"))
  }

  # ---- CVD risk reference --------------------------------------------------
  if (!is.na(s$country_ISO)) {
    ref_codes = unique(haven::read_dta("scripts/functions/risk_ref_data.dta")$ccode)
    s$ISO_existence = s$CVD_ISO %in% ref_codes
    if (!s$ISO_existence) {
      problems = c(problems, paste0(
        "cvd_iso: '", s$CVD_ISO, "' has no CVD risk chart. Set cvd_iso to the 3-letter ISO code of ",
        "your country (or of a similar country if yours has no chart)."))
    }
  }

  if (length(problems) > 0) {
    stop("Please fix ", config_file, ":\n  - ", paste(problems, collapse = "\n  - "), call. = FALSE)
  }

  # ---- folders -------------------------------------------------------------
  # Forward slashes, also on Windows: some scripts build R code from these paths
  s$survey_dir = normalizePath(survey_dir, winslash = "/")
  s$input_dir = normalizePath(s$input_dir, winslash = "/")
  # outputs/ holds only final outputs; intermediate files go to temp/,
  # which script 1b empties at the start of every run
  dir.create(s$output_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(s$output_dir)) {
    stop("output_dir: could not create the folder ", s$output_dir, call. = FALSE)
  }
  s$output_dir = normalizePath(s$output_dir, winslash = "/")
  s$temp_dir = file.path(s$survey_dir, "temp")   # intermediate files stay in the survey folder
  dir.create(s$temp_dir, showWarnings = FALSE)
  s$survey_name = survey

  for (name in names(s)) assign(name, s[[name]], envir = envir)
  message("Survey: ", survey, " (", s$country, ", ", s$country_ISO, ", ", s$survey_year, ")",
          "\nInputs:  ", s$input_dir,
          "\nOutputs: ", s$output_dir,
          "\nTemp:    ", s$temp_dir,
          "\nComparison: ", if (s$run_comparison)
            paste0(basename(s$input_comparison_file), " (", s$previous_survey_year, "): scripts 6 to 8 will run")
          else paste0("none (", basename(s$input_comparison_file), " not in data_input): scripts 6 to 8 are skipped"),
          if (isTRUE(s$use_llm)) "" else "\nLLM:     off (use_llm = FALSE): report text is placeholder text")
  invisible(s)
}
