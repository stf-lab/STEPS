# ===========================================================
# Number check of the AI-written report text (script 5)
# ===========================================================
# The LLM writes the report text from the numbers R computed (script 3b:
# rev_comp_indicator_results). This check makes sure it did not invent or
# change any number: every number in the AI text is looked up in what R
# produced for that part of the report:
#   - estimates, confidence limits, p-values and counts of the results
#     (allowing rounding to the precision written in the text, e.g. 12.3
#     or 12 for 12.34)
#   - numbers in R's own labels and settings: age groups (18–29),
#     indicator titles and definitions from the input matrix (5 servings,
#     150 minutes), figure titles and values, survey year, previous survey
#     year, minimum denominator
#   - the difference between two estimates of the same subsection
#     (e.g. "8.4 percentage points higher")
# Mentions of Figure N / Table N are not checked here (they become live
# references). Background text: the LLM adds mortality statistics from
# its own knowledge, so those numbers cannot come from R and are flagged
# for the authors to check against the cited source (years in citations
# and other years are accepted).
# Every number found is written to outputs/<ISO>-<year>_report_number_check.csv
# (section, part, sentence, number, status); numbers not found are
# highlighted in GREEN in the report (yellow stays for text that needs a
# person: placeholders, remarks of the LLM) and listed in the console.

# Method constants the text may quote (not survey results)
number_check_constants = c(95, 0.05)   # 95% confidence intervals; significance level p < 0.05

# All numbers checked are collected here (one row per number)
number_check_log = data.frame(section = character(0), part = character(0), sentence = character(0),
                              number = character(0), status = character(0))

# -----------------------------------------------------------
# Function: number_tokens
# The numbers written in a text, with their position: "1,234" counts as
# 1234, "12.5" as one number. in_ref = TRUE for the numbers of a
# "Figure N" / "Table N" mention.
# -----------------------------------------------------------
number_tokens = function(text) {
  pattern = "(?<![0-9.,])[0-9]{1,3}(?:,[0-9]{3})+(?:\\.[0-9]+)?(?![0-9])|(?<![0-9.,])[0-9]+(?:\\.[0-9]+)?"
  hits = gregexpr(pattern, text, perl = TRUE)[[1]]
  if (hits[1] < 0) return(data.frame(start = integer(0), end = integer(0), token = character(0),
                                     value = numeric(0), decimals = integer(0), in_ref = logical(0)))
  len = attr(hits, "match.length")
  token = substring(text, hits, hits + len - 1)
  clean = gsub(",", "", token)
  decimals = ifelse(grepl("\\.", clean), nchar(sub("^[0-9]*\\.", "", clean)), 0L)

  # Numbers of "Figure 3", "Tables 2 and 4", ... mentions
  labels = unique(c("Figures?", "Tables?",
                    if (exists("translated_figure_label")) translated_figure_label,
                    if (exists("translated_table_label")) translated_table_label))
  ref_pattern = paste0("\\b(", paste(labels, collapse = "|"), ")\\s+\\d+(?:\\s*(?:,|and|&|to|–|-)\\s*\\d+)*")
  refs = gregexpr(ref_pattern, text, perl = TRUE, ignore.case = TRUE)[[1]]
  in_ref = rep(FALSE, length(hits))
  if (refs[1] > 0) {
    ref_end = refs + attr(refs, "match.length") - 1
    in_ref = vapply(hits, function(h) any(h >= refs & h <= ref_end), logical(1))
  }
  data.frame(start = as.integer(hits), end = as.integer(hits + len - 1), token = token,
             value = as.numeric(clean), decimals = as.integer(decimals), in_ref = in_ref,
             stringsAsFactors = FALSE)
}

# -----------------------------------------------------------
# Function: number_reference
# What R produced for one part of the report, for the check:
# tab: rows of rev_comp_indicator_results; texts: R's own texts (matrix
# definitions, figure titles and values) whose numbers may be quoted
# -----------------------------------------------------------
number_reference = function(tab = NULL, texts = NULL) {
  tab = as.data.frame(tab)
  num_cols = names(tab)[vapply(tab, is.numeric, logical(1))]
  chr_cols = setdiff(names(tab), num_cols)
  values = unlist(tab[num_cols], use.names = FALSE)
  est_cols = grep("^estimate", num_cols, value = TRUE)
  p_cols = grep("p_value", num_cols, value = TRUE)
  label_text = c(unlist(lapply(tab[chr_cols], as.character), use.names = FALSE), texts)
  label_text = label_text[!is.na(label_text)]
  # (labels are kept as written, so "29.0" in the text does not pass as the "29" of "18–29")
  label_values = if (length(label_text)) gsub(",", "", number_tokens(paste(label_text, collapse = " \n "))$token) else character(0)
  settings = c(if (exists("survey_year")) survey_year, if (exists("previous_survey_year")) previous_survey_year,
               if (exists("denom_limit")) denom_limit, number_check_constants)
  finite = function(x) { x = unique(as.numeric(x)); x[is.finite(x)] }
  # estimate with its CI, one row per result (to check "12.3% (95% CI 8.4–17.7)" as a whole)
  low_col = grep("^ci_low", num_cols, value = TRUE)[1]; high_col = grep("^ci_high", num_cols, value = TRUE)[1]
  triples = if (length(est_cols) && !is.na(low_col) && !is.na(high_col)) {
    m = cbind(tab[[est_cols[1]]], tab[[low_col]], tab[[high_col]]); m[stats::complete.cases(m), , drop = FALSE]
  } else matrix(numeric(0), 0, 3)
  list(values = finite(values),
       estimates = finite(unlist(tab[est_cols], use.names = FALSE)),
       pvalues = finite(unlist(tab[p_cols], use.names = FALSE)),
       triples = triples,
       labels = unique(c(label_values, as.character(settings))))
}

# Two references combined (e.g. all sections, for the executive summary)
combine_number_references = function(refs) {
  out = list()
  for (k in c("values", "estimates", "pvalues", "labels")) out[[k]] = unique(unlist(lapply(refs, `[[`, k)))
  out$triples = do.call(rbind, c(list(matrix(numeric(0), 0, 3)), lapply(refs, `[[`, "triples")))
  out
}

# -----------------------------------------------------------
# Function: check_text_numbers
# Checks every number in `text` against `ref` (from number_reference),
# adds them to number_check_log and returns the numbers not found (as
# written), for highlighting. background = TRUE: text with statistics
# from the LLM's own knowledge (years accepted, the rest flagged
# as "not from the survey data").
# -----------------------------------------------------------
decimals_of = function(x) ifelse(grepl("\\.", x), nchar(sub("^[0-9]*\\.", "", x)), 0L)

check_text_numbers = function(text, ref, section, part, background = FALSE) {
  text = paste(text, collapse = "\n")
  tok = number_tokens(text)
  tok = tok[!tok$in_ref, , drop = FALSE]
  if (nrow(tok) == 0) return(character(0))
  same = function(a, b) abs(a - b) < 1e-9

  # Sentences, to show each number in its context in the CSV file
  sent_end = c(gregexpr("[.!?](\\s+|$)", text, perl = TRUE)[[1]], nchar(text))
  sent_end = sort(unique(sent_end[sent_end > 0]))
  sent_start = c(1, head(sent_end, -1) + 1)

  status = character(nrow(tok))
  for (k in seq_len(nrow(tok))) {
    v = tok$value[k]; d = tok$decimals[k]
    before = substr(text, max(1, tok$start[k] - 6), tok$start[k] - 1)
    after = substr(text, tok$end[k] + 1, tok$end[k] + 40)
    # an estimate followed by its CI: "12.3% (95% CI 8.4–17.7)", "84.2 mg/dl (95% CI: 81.3-87.1)"
    ci = regmatches(after, regexec("^\\s*(?:%|[a-zA-Z/²]{1,8})?\\s*[(;,]?\\s*95\\s*%\\s*CI:?\\s*([0-9.]+)\\s*(?:–|-|to)\\s*([0-9.]+)", after, perl = TRUE))[[1]]
    is_p = grepl("\\bp\\s*(=|<|≤|>|of|value of)?\\s*$", before, ignore.case = TRUE, perl = TRUE)
    status[k] =
      if (length(ci) == 3 && nrow(ref$triples) > 0) {
        # the estimate and both CI limits must come from the same row of the results
        lo = as.numeric(ci[2]); hi = as.numeric(ci[3]); dl = decimals_of(ci[2]); dh = decimals_of(ci[3])
        if (any(same(round(ref$triples[, 1], d), v) & same(round(ref$triples[, 2], dl), lo) &
                same(round(ref$triples[, 3], dh), hi))) "ok: estimate with its CI"
        else "CHECK: estimate and CI not found together in R results"
      }
      else if (gsub(",", "", tok$token[k]) %in% ref$labels) "ok: label, year or setting"
      else if (is_p && grepl("[<≤]\\s*$", before) && any(ref$pvalues <= v + 1e-12)) "ok: p-value"
      else if (is_p && any(same(round(ref$pvalues, d), v))) "ok: p-value"
      else if (any(same(round(ref$values, d), v))) "ok: estimate or CI"
      # a difference between two estimates, when the text says so ("8.4
      # percentage points higher")
      else if (!background && length(ref$estimates) > 1 && d <= 1 &&
               grepl("^\\s*%?\\s*(to [0-9.]+ )?(percentage )?(points?|pp|[a-zA-Z/]{1,8} (higher|lower|more|less))\\b", after) &&
               any(abs(abs(outer(ref$estimates, ref$estimates, "-")) - v) <= 10^-d + 1e-9))
        "ok: difference of two estimates"
      else if (background && d == 0 && v >= 1900 && v <= 2100)
        "ok: year"   # years in background text (citations, 'in 2019'); the statistics around them are checked
      else if (background) "CHECK: not from the survey data (check the cited source)"
      else "CHECK: not found in R results"
  }
  sentence = vapply(tok$start, function(s) {
    i = max(which(sent_start <= s)); trimws(substr(text, sent_start[i], sent_end[i]))
  }, character(1))
  number_check_log <<- rbind(number_check_log, data.frame(
    section = section, part = part, sentence = sentence, number = tok$token, status = status))
  unique(tok$token[startsWith(status, "CHECK")])
}

# -----------------------------------------------------------
# Function: number_chunks
# Text pieces for add_text_paragraph: the numbers in `flag` (as written)
# get the green `marked` style, the rest goes through reference_chunks
# (live Figure/Table references). Numbers of Figure/Table mentions are
# never split off.
# -----------------------------------------------------------
number_chunks = function(text, plain, marked, refs, flag) {
  tok = number_tokens(text)
  tok = tok[!tok$in_ref & tok$token %in% flag, , drop = FALSE]
  if (nrow(tok) == 0) return(reference_chunks(text, plain, refs))
  chunks = list(); start = 1
  for (k in seq_len(nrow(tok))) {
    if (tok$start[k] > start) chunks = c(chunks, reference_chunks(substr(text, start, tok$start[k] - 1), plain, refs))
    chunks[[length(chunks) + 1]] = ftext(tok$token[k], marked)
    start = tok$end[k] + 1
  }
  if (start <= nchar(text)) chunks = c(chunks, reference_chunks(substr(text, start, nchar(text)), plain, refs))
  chunks
}

# -----------------------------------------------------------
# Function: write_number_check
# Saves the CSV file and prints the summary in the console
# -----------------------------------------------------------
write_number_check = function(file) {
  write.csv(number_check_log, file, row.names = FALSE, fileEncoding = "UTF-8")
  flagged = number_check_log[startsWith(number_check_log$status, "CHECK"), ]
  message("\nNumber check of the AI text: ", nrow(number_check_log), " numbers checked against the R results, ",
          nrow(number_check_log) - nrow(flagged), " found, ", nrow(flagged),
          " not found (highlighted in green in the report). Details: ", basename(file))
  message("  In the report, green = a number not confirmed against the R results (check it); ",
          "yellow = text that needs a person (placeholders, notes of the LLM).")
  if (nrow(flagged) > 0) {
    by_part = aggregate(number ~ section + part, data = flagged, FUN = function(x) paste(unique(x), collapse = ", "))
    message(paste0("  - ", by_part$section, ifelse(nzchar(by_part$part), paste0(" > ", by_part$part), ""),
                   ": ", by_part$number, collapse = "\n"))
  }
  invisible(flagged)
}
