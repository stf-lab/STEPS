############################################################
## Build the synthetic smoke test dataset
############################################################
#
# Writes the four input files the smoke test needs into tests/smoke/fixtures/.
# The committed fixtures were made with this script; re-run it only if the
# demo inputs in surveys/EXAMPLE/data_input/ change shape (new columns, new matrix rows).
#
# Usage, from the repository root:
#   Rscript STEPS_data_analysis/tests/smoke/make_synthetic_data.R [--n=600] [--seed=2026]
#
# How the data is made synthetic:
#   - rows are drawn at random from the demo dataset shipped in surveys/EXAMPLE/data_input/,
#     balanced across sex x age group, so skip patterns between questions
#     stay consistent within a row;
#   - ids, PSUs and strata are replaced with made-up ones (2 strata x 10 PSUs
#     per region, so every stratum has several PSUs);
#   - physical and biochemical measurements are jittered by up to +/-5% and
#     BMI is recomputed from the jittered height and weight;
#   - weights are rescaled so each weight variable sums to the same total.
# The indicator matrix and XLS form are copied unchanged.
#
# The demo matrix uses a "wstep3lab" weight that the demo data lacks; the
# synthetic data adds it (copied from wstep3) so step 1b can run.

suppressPackageStartupMessages({
  library(openxlsx)
  library(dplyr)
})

args = commandArgs(trailingOnly = FALSE)
script_path = sub("^--file=", "", grep("^--file=", args, value = TRUE))
smoke_dir = normalizePath(dirname(script_path))
project_dir = normalizePath(file.path(smoke_dir, "..", ".."))
user_args = commandArgs(trailingOnly = TRUE)
arg_value = function(name, default) {
  hit = grep(paste0("^--", name, "="), user_args, value = TRUE)
  if (length(hit) == 0) default else sub(paste0("^--", name, "="), "", hit[1])
}
n_rows = as.integer(arg_value("n", "600"))
seed = as.integer(arg_value("seed", "2026"))

source_dir = file.path(project_dir, "surveys", "EXAMPLE", "data_input")
out_dir = file.path(smoke_dir, "fixtures")
dir.create(out_dir, showWarnings = FALSE)

# Columns holding measurements (jittered); special codes are left alone
measure_cols = c("m4a","m4b","m5a","m5b","m6a","m6b","m16a","m16b","m16c",
                 "m11","m12","m14","m15","b5","b8")
special_codes = c(66, 77, 88, 99, 666, 777, 888, 999, 6666, 7777, 8888, 9999)

make_synthetic = function(source_file, seed) {
  set.seed(seed)
  src = read.xlsx(source_file)
  names_lower = tolower(names(src))

  # Balanced draw across sex x age group
  groups = split(seq_len(nrow(src)), interaction(src$sex, src$agerange, drop = TRUE))
  per_group = ceiling(n_rows / length(groups))
  picked = unlist(lapply(groups, function(idx) idx[sample.int(length(idx), min(per_group, length(idx)))]))
  syn = src[sample(picked, min(n_rows, length(picked))), , drop = FALSE]
  rownames(syn) = NULL

  # Made-up survey design: per region, 2 strata x 10 PSUs
  syn$id = seq_len(nrow(syn))
  region_num = as.integer(factor(syn$region))
  syn$stratum = (region_num - 1) * 2 + sample(1:2, nrow(syn), replace = TRUE)
  syn$psu = syn$stratum * 1000 + sample(1:10, nrow(syn), replace = TRUE)

  # Jitter measurements
  for (col in intersect(measure_cols, names(syn))) {
    x = suppressWarnings(as.numeric(syn[[col]]))
    ok = !is.na(x) & !(x %in% special_codes)
    digits = if (col %in% c("m11","m12","b5","b8")) 1 else 0
    x[ok] = round(x[ok] * runif(sum(ok), 0.95, 1.05), digits)
    syn[[col]] = x
  }
  if (all(c("bmi2","m11","m12") %in% names(syn))) {
    h = syn$m11; w = syn$m12
    ok = !is.na(h) & !is.na(w) & h > 50 & h < 300 & w > 10 & w < 400
    syn$bmi2[ok] = round(w[ok] / (h[ok] / 100)^2, 1)
  }

  # Weights: add the missing lab weight, then rescale to the source totals
  if (!"wstep3lab" %in% names(syn) && "wstep3" %in% names(syn)) {
    syn$wstep3lab = syn$wstep3
    src$wstep3lab = src$wstep3
  }
  for (wcol in grep("^wstep", names(syn), value = TRUE)) {
    total = sum(src[[wcol]], na.rm = TRUE)
    syn[[wcol]] = syn[[wcol]] * total / sum(syn[[wcol]], na.rm = TRUE)
  }
  syn
}

write.xlsx(make_synthetic(file.path(source_dir, "ISO_data.xlsx"), seed),
           file.path(out_dir, "ISO_data.xlsx"))
write.xlsx(make_synthetic(file.path(source_dir, "ISO_data_for_comparison.xlsx"), seed + 1),
           file.path(out_dir, "ISO_data_for_comparison.xlsx"))
invisible(file.copy(file.path(source_dir, c("ISO_input_matrix.xlsx", "ISO_xls_form.xlsx")),
          out_dir, overwrite = TRUE))

message("Wrote synthetic inputs (", n_rows, " rows, seed ", seed, ") to ", out_dir)
