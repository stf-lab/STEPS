############################################################
## SCRIPT FOR GENERATING NUMBERED CHARTS FOR THE REPORT
############################################################
#
# Makes charts of the key fact sheet indicators (the indicators that have a
# factsheet_desc in the input matrix), numbered in the order they appear in
# the report: Figure 1, Figure 2, ... Three kinds of chart:
#   - one prevalence (e.g. current smoking): doughnuts for both sexes, men
#     and women with the 95% CI under each, and bars with 95% CI by age group
#   - categories of one indicator (e.g. BMI classes, smoking status): a
#     segmented doughnut with the fact sheet value in the centre
#   - diagnosed / on treatment / controlled among those with a condition
#     (hypertension, diabetes, cholesterol): one care cascade with 95% CI
# Plus one overview chart (not numbered, not in the report):
#   overview_selected_risk_factors.emf, both sexes, one bar per risk factor
#
# Output, in the survey's outputs/figures folder (the list in temp/):
#   figNN_<indicator>.emf   the chart as EMF (vector, transparent background):
#                           sharp at any size, goes straight into the Word
#                           report, and can be ungrouped and edited in Word or
#                           PowerPoint
#   figure_list.csv         number, title and key values of every figure;
#                           script 4 gives this list to the LLM so the text
#                           can cite "Figure N", and places each figure next
#                           to its text
#
# Script 4 runs this script itself if it has not been run yet.

# -----------------------------------------------------------
# Report numbers (also used by script 4 for the narrative)
# -----------------------------------------------------------

# Combine column and row stratification variables for narrative interpretation
narrative_strat = c(col_strat_variable, row_strat_variables)

# Run the computation function across all reporting sections
rev_comp_indicator_results_list = future_lapply(
  unique(reporting_matrix$section),
  FUN = rev_comp_numbers
)

# Combine all section-level results into a single dataframe
rev_comp_indicator_results = do.call(rbind, rev_comp_indicator_results_list)

# Dropping indicators with less than denom_limit (min_denominator in survey_config.R)
rev_comp_indicator_results = rev_comp_indicator_results %>%
                             dplyr::filter(total_n >= denom_limit) %>%
                             dplyr::select(-total_n)

### Rounding numerical estimates to 1 decimal place
# Identify columns containing estimates and confidence intervals
estimate_lo_hi = grep('estimate|low|high', names(rev_comp_indicator_results), v=T)

##
rev_comp_indicator_results = rev_comp_indicator_results %>%
  mutate(across(all_of(estimate_lo_hi), ~ round(.x, 1)))%>%
  unique()

# -----------------------------------------------------------
# Chart settings
# -----------------------------------------------------------

# Each chart is saved twice: EMF (vector, used in the Word report) in
# outputs/charts/emf/ and PNG (300 dpi, for slides, web, e-mail) in outputs/charts/png/
charts_dir = file.path(output_dir, "charts")
charts_emf_dir = file.path(charts_dir, "emf")
charts_png_dir = file.path(charts_dir, "png")
dir.create(charts_emf_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(charts_png_dir, showWarnings = FALSE, recursive = TRUE)

# Remove charts from an earlier run, so numbering always starts clean
unlink(list.files(c(charts_emf_dir, charts_png_dir),
                  pattern = "^(fig[0-9]+|overview)_.*\\.(emf|png)$", full.names = TRUE))

chart_width_cm = 16      # fits the report page width (A4, 2.54 cm margins)

# Colours (muted blue/teal, light grey background rings)
colour_total  = "#23968a"   # both sexes
colour_men    = "#3478b5"
colour_women  = "#a8659a"
colour_groups = "#2a9d8f"   # age groups and other row stratifiers
colour_track  = "#e9ecef"   # grey ring / bar background
colour_text   = "#1f2933"
colour_muted  = "#6b7785"
category_colours = c("#24496b", "#3480a8", "#2a9d8f", "#5cbf95", "#e3b04b", "#d9705a", "#9b7bb5", "#8c96a3")
cascade_colours  = c("#24496b", "#3480a8", "#2a9d8f", "#5cbf95")

# Panel titles: the column stratifier (sex) and the row stratifiers
col_strat_title = ifelse(col_strat_variable[1] == "sex", "Sex",
                         tools::toTitleCase(col_strat_variable[1]))
strat_titles = setNames(c(col_strat_title, row_strat_variable_titles),
                        c(col_strat_variable[1], row_strat_variables))

# Transparent background, so the charts sit on any page colour
transparent = element_rect(fill = NA, colour = NA)

chart_theme = theme_void(base_size = 9) +
  theme(text = element_text(colour = colour_text),
        plot.background = transparent, panel.background = transparent,
        plot.margin = margin(4, 4, 4, 4))

# Save a chart as EMF (vector) with a transparent background
# Save one chart as EMF and PNG, both with a transparent background
save_chart = function(file_stub, p, height_cm) {
  ggsave(file.path(charts_emf_dir, paste0(file_stub, ".emf")), p, device = devEMF::emf,
         width = chart_width_cm, height = height_cm, units = "cm", bg = "transparent")
  ggsave(file.path(charts_png_dir, paste0(file_stub, ".png")), p, device = "png",
         width = chart_width_cm, height = height_cm, units = "cm", dpi = 300, bg = "transparent")
}

# -----------------------------------------------------------
# Helper functions
# -----------------------------------------------------------

# Turn a fact sheet description into a chart title:
# "1. Percentage who currently smoke tobacco" -> "Percentage who currently smoke tobacco"
# A long definition in brackets becomes the subtitle.
clean_fig_title = function(x) {
  x = gsub("[\r\n]+", " ", x)
  x = gsub("^\\s*[0-9]+\\.\\s*", "", x)          # leading "1. "
  x = gsub("(\u2020|\\*)+\\s*$", "", x)        # footnote marks (dagger, *) at the end
  x = trimws(gsub("\\s+", " ", x))
  title = x; subtitle = ""
  bracket = regexpr(" \\(", x)
  if (nchar(x) > 70 && bracket > 0) {
    title = trimws(substr(x, 1, bracket - 1))
    subtitle = trimws(substr(x, bracket + 1, nchar(x)))
    subtitle = sub("^\\((.*)\\)$", "\\1", subtitle)
  }
  list(title = title, subtitle = subtitle)
}

# Short label for the centre of a doughnut:
# "Percentage who are lifetime abstainers" -> "lifetime abstainers"
short_label = function(x) {
  x = sub("\\s*\\(.*$", "", x)
  x = sub("^Percentage (who are|who|with|of the population)\\s+", "", x)
  x = sub("^Percentage\\s+", "", x)
  x
}

# First letter upper case
first_upper = function(x) paste0(toupper(substr(x, 1, 1)), substr(x, 2, nchar(x)))

# Short file-name friendly name: "Percentage who currently smoke tobacco" ->
# "currently_smoke_tobacco"
fig_slug = function(x) {
  words = tolower(unlist(strsplit(x, "[^A-Za-z0-9]+")))
  words = words[nzchar(words) & !words %in% c("percentage", "who", "are", "with", "the",
                                              "of", "a", "an", "and", "or", "to", "their",
                                              "among", "those", "on", "for", "in", "any")]
  paste(head(words, 5), collapse = "_")
}

# Words used to match a fact sheet description to one category of a
# multi-category indicator (e.g. "lifetime abstainers" in alcohol status)
match_words = function(x) {
  w = tolower(unlist(strsplit(x, "[^A-Za-z0-9]+")))
  w = w[nzchar(w) & !w %in% c("percentage", "who", "are", "with", "the", "of", "in",
                              "or", "and", "a", "an", "to", "on", "not", "among", "those")]
  unique(substr(w, 1, 5))
}

pct = function(x, unit = "%") paste0(sprintf("%.1f", x), unit)
ci_text = function(lo, hi) ifelse(is.na(lo), "", paste0("95% CI ", sprintf("%.1f", lo), "\u2013", sprintf("%.1f", hi)))

# The numbers of one indicator category with estimate / ci_low / ci_high columns
indicator_values = function(ind_results, subtitle) {
  dat = ind_results %>%
    dplyr::filter(ind_subtitle %in% subtitle) %>%
    dplyr::filter(stratifier %in% c("Total", names(strat_titles)))
  names(dat)[grep("^estimate", names(dat))[1]] = "estimate"
  names(dat)[grep("^ci_low", names(dat))[1]]  = "ci_low"
  names(dat)[grep("^ci_high", names(dat))[1]] = "ci_high"
  dat
}

# "Both sexes 12.3% (95% CI 8.4-17.7); Men ..." for the LLM
values_text = function(labels, est, lo, hi, unit = "%") {
  paste0(labels, " ", sprintf("%.1f", est), unit,
         ifelse(is.na(lo), "", paste0(" (95% CI ", sprintf("%.1f", lo), "-", sprintf("%.1f", hi), ")")),
         collapse = "; ")
}

# Bars with 95% CI by row stratifier (age group ...); also used alone for
# means and medians
make_group_bars = function(dat, is_percent, show_axis_title = TRUE) {
  unit = if (is_percent) "%" else ""
  y_top = max(c(dat$estimate, dat$ci_high), na.rm = TRUE)
  ggplot(dat, aes(x = category, y = estimate)) +
    geom_col(aes(fill = bar_colour), width = 0.62) +
    geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.15,
                  linewidth = 0.35, colour = colour_text, na.rm = TRUE) +
    geom_text(aes(y = pmax(ci_high, estimate, na.rm = TRUE), label = pct(estimate, unit)),
              vjust = -0.7, size = 2.9, fontface = "bold", colour = colour_text) +
    facet_grid(. ~ panel, scales = "free_x", space = "free_x", switch = "x") +
    scale_fill_identity() +
    scale_y_continuous(limits = c(0, y_top * 1.18), expand = expansion(mult = c(0, 0))) +
    labs(x = NULL, y = if (show_axis_title && is_percent) "Percentage (%)" else NULL) +
    theme_minimal(base_size = 9) +
    theme(panel.grid = element_blank(),
          axis.text.y = element_blank(),
          axis.text.x = element_text(size = 8.5, colour = colour_text),
          axis.title.y = element_text(colour = colour_muted),
          # Panel name ("Age group (years)") under the group labels, like an axis title
          strip.placement = "outside",
          strip.text = element_text(size = 9, colour = colour_text, margin = margin(4, 0, 3, 0)),
          panel.spacing.x = unit(1.5, "lines"),
          plot.background = transparent, panel.background = transparent,
          plot.margin = margin(6, 4, 4, 4))
}

# Doughnuts with the percentage in the centre: both sexes, men, women
make_sex_doughnuts = function(dat) {
  dat = dat %>% mutate(strip = paste0(category, "\n", ci_text(ci_low, ci_high)))
  dat$strip = factor(dat$strip, levels = dat$strip)
  ggplot(dat) +
    geom_rect(aes(xmin = 3, xmax = 4, ymin = 0, ymax = 100), fill = colour_track) +
    geom_rect(aes(xmin = 3, xmax = 4, ymin = 0, ymax = estimate, fill = bar_colour)) +
    geom_text(aes(x = 0, y = 0, label = pct(estimate)), size = 6, fontface = "bold", colour = colour_text) +
    coord_polar(theta = "y") +
    xlim(0, 4) +
    facet_wrap(~ strip, nrow = 1, strip.position = "bottom") +
    scale_fill_identity() +
    chart_theme +
    theme(strip.text = element_text(size = 8.5, colour = colour_text, lineheight = 1.1,
                                    margin = margin(2, 0, 2, 0)))
}

# Segmented doughnut: every category of an indicator (both sexes), one
# category's value in the centre, legend with values
make_segment_doughnut = function(dat, centre_value, centre_label) {
  dat = dat %>% mutate(category = gsub("\\s*\n\\s*", " ", category),
                       end = cumsum(estimate), start = end - estimate,
                       legend = paste0(category, "   ", pct(estimate)))
  dat$legend = factor(dat$legend, levels = dat$legend)
  ggplot(dat) +
    geom_rect(aes(xmin = 3, xmax = 4, ymin = start, ymax = end, fill = legend),
              colour = "white", linewidth = 1.2) +
    annotate("text", x = 0, y = 0, label = pct(centre_value), size = 7, fontface = "bold", colour = colour_text) +
    annotate("text", x = 1.3, y = sum(dat$estimate) / 2, label = stringr::str_wrap(centre_label, 16),
             lineheight = 0.95,
             size = 3, colour = colour_muted) +
    coord_polar(theta = "y") +
    xlim(0, 4) +
    scale_fill_manual(values = rep(category_colours, length.out = nrow(dat)), name = NULL) +
    chart_theme +
    theme(legend.text = element_text(size = 8.5, colour = colour_text),
          legend.key.size = unit(0.35, "cm"))
}

# Care cascade: 100% with the condition, then diagnosed, treated, controlled
make_cascade = function(dat, condition) {
  dat = rbind(data.frame(category = first_upper(condition), estimate = 100, ci_low = NA, ci_high = NA),
              dat[, c("category", "estimate", "ci_low", "ci_high")])
  dat$category = factor(dat$category, levels = dat$category)
  dat$bar_colour = rep(cascade_colours, length.out = nrow(dat))
  ggplot(dat, aes(x = category, y = estimate)) +
    geom_col(aes(fill = bar_colour), width = 0.72) +
    geom_errorbar(aes(ymin = ci_low, ymax = ci_high), width = 0.12, linewidth = 0.4,
                  colour = colour_text, na.rm = TRUE) +
    geom_text(aes(y = pmax(ci_high, estimate, na.rm = TRUE),
                  label = ifelse(estimate == 100, "100%", pct(estimate))),
              vjust = -0.6, size = 3.6, fontface = "bold", colour = colour_text) +
    scale_fill_identity() +
    scale_y_continuous(limits = c(0, 115), breaks = c(0, 25, 50, 75, 100),
                       labels = function(x) paste0(x, "%"), expand = expansion(mult = c(0, 0))) +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 9) +
    theme(panel.grid = element_blank(),
          axis.text.x = element_text(size = 9.5, colour = colour_text),
          axis.text.y = element_text(colour = colour_muted),
          plot.background = transparent, panel.background = transparent,
          plot.margin = margin(6, 4, 4, 4))
}

# Overview: one progress bar per risk factor (both sexes)
make_overview = function(dat) {
  dat = dat %>% mutate(label = factor(label, levels = rev(label)))
  ggplot(dat, aes(y = label)) +
    geom_col(aes(x = 100), fill = colour_track, width = 0.32) +
    geom_col(aes(x = estimate), fill = colour_total, width = 0.32) +
    geom_text(aes(x = 0, label = label), hjust = 0, nudge_y = 0.42, size = 3, colour = colour_text) +
    geom_text(aes(x = 100, label = pct(estimate)), hjust = 1, nudge_y = 0.42, size = 3,
              fontface = "bold", colour = colour_text) +
    scale_x_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0))) +
    labs(title = "Prevalence of selected risk factors",
         subtitle = paste0("Adults, both sexes (%), ", country, " ", survey_year),
         caption = "Weighted prevalence estimates") +
    chart_theme +
    theme(plot.title = element_text(face = "bold", size = 11, margin = margin(0, 0, 3, 0)),
          plot.subtitle = element_text(colour = colour_muted, size = 8.5, margin = margin(0, 0, 8, 0)),
          plot.caption = element_text(colour = colour_muted, size = 7.5, hjust = 0))
}

# Add panel names and colours to the numbers of one indicator category
add_panels = function(dat) {
  has_sex_panel = col_strat_variable[1] %in% dat$stratifier
  dat = dat %>%
    mutate(panel = ifelse(stratifier == "Total",
                          ifelse(has_sex_panel, strat_titles[col_strat_variable[1]], "Total"),
                          strat_titles[stratifier]),
           category = ifelse(stratifier == "Total",
                             ifelse(has_sex_panel, "Both sexes", "Total"), category),
           bar_colour = case_when(stratifier == "Total" ~ colour_total,
                                  category %in% c("Men", "Male", "Males") ~ colour_men,
                                  category %in% c("Women", "Female", "Females") ~ colour_women,
                                  TRUE ~ colour_groups))
  dat$panel = droplevels(factor(dat$panel, levels = unique(c(strat_titles[col_strat_variable[1]], "Total", strat_titles))))
  dat$category = factor(dat$category, levels = unique(dat$category))
  dat
}

# Save one figure as EMF and PNG and return its row for the figure list
fig_rows = list()
fig_no = 0
overview_rows = list()

save_figure = function(p, height_cm, title, subtitle, sec, sub, shows, key_values) {
  fig_no <<- fig_no + 1
  file_stub = sprintf("fig%02d_%s", fig_no, fig_slug(title))
  save_chart(file_stub, p, height_cm)
  fig_rows[[fig_no]] <<- data.frame(
    figure_no = fig_no, section_title = sec, sub_section_text = sub,
    title = title, subtitle = subtitle, shows = shows, key_values = key_values,
    emf_file = paste0(file_stub, ".emf"),
    width_cm = chart_width_cm, height_cm = height_cm, stringsAsFactors = FALSE)
}

# -----------------------------------------------------------
# Make the charts, in report order
# -----------------------------------------------------------

care_pattern = "diagnos|treatment|medication|controlled"

for (sec in unique(reporting_matrix$section_title)) {

  sec_matrix = reporting_matrix %>% dplyr::filter(section_title == sec) %>% arrange(order_ind)

  for (sub in unique(sec_matrix$sub_section_text)) {

    sub_matrix = sec_matrix %>%
      dplyr::filter(sub_section_text == sub, !is.na(factsheet_desc), trimws(factsheet_desc) != "") %>%
      arrange(table_order)
    if (nrow(sub_matrix) == 0) next

    # ---- Care cascade: diagnosed / treated / controlled among those with X
    is_care = grepl("among those with", sub_matrix$factsheet_desc, ignore.case = TRUE) &
              grepl(care_pattern, sub_matrix$factsheet_desc, ignore.case = TRUE)
    if (sum(is_care) >= 2) {
      care = sub_matrix[is_care, ]
      cascade = NULL
      for (k in seq_len(nrow(care))) {
        dat = indicator_values(rev_comp_indicator_results %>% dplyr::filter(arrange_num == care$arrange_num[k]),
                               unique((rev_comp_indicator_results %>%
                                         dplyr::filter(arrange_num == care$arrange_num[k]))$ind_subtitle)[1]) %>%
              dplyr::filter(stratifier == "Total")
        if (nrow(dat) == 0) next
        dat$category = first_upper(ifelse(is.na(dat$ind_subtitle) | dat$ind_subtitle == "",
                                          short_label(clean_fig_title(care$factsheet_desc[k])$title),
                                          dat$ind_subtitle))
        cascade = rbind(cascade, dat[1, c("category", "estimate", "ci_low", "ci_high")])
      }
      if (!is.null(cascade) && nrow(cascade) >= 2) {
        condition = trimws(sub(".*among those with\\s+", "", clean_fig_title(care$factsheet_desc[1])$title,
                               ignore.case = TRUE))
        save_figure(make_cascade(cascade, condition), 8.5,
                    title = paste0("Care cascade among people with ", condition),
                    subtitle = "", sec = sec, sub = sub,
                    shows = paste0("among people with ", condition,
                                   " (100%), the percentage diagnosed, on treatment and controlled, both sexes, with 95% confidence intervals"),
                    key_values = values_text(cascade$category, cascade$estimate, cascade$ci_low, cascade$ci_high))
      }
      sub_matrix = sub_matrix[!is_care, ]
    }

    for (k in seq_len(nrow(sub_matrix))) {

      ind = sub_matrix[k, ]
      ind_results = rev_comp_indicator_results %>% dplyr::filter(arrange_num == ind$arrange_num)
      if (nrow(ind_results) == 0) next   # too few respondents: no numbers, no chart

      is_percent = grepl("categorical", ind$type)
      subtitles = unique(ind_results$ind_subtitle)
      fs_lines = trimws(unlist(strsplit(ind$factsheet_desc, ";")))
      fs_lines = fs_lines[nzchar(fs_lines)]

      # Category of the indicator each fact sheet line is about
      fs_subtitle = sapply(fs_lines, function(desc) {
        if (length(subtitles) == 1) return(subtitles[1])
        score = sapply(subtitles, function(s) length(intersect(match_words(desc), match_words(s))))
        subtitles[which.max(score)]
      })

      # ---- Several categories (BMI classes, smoking status ...): segmented doughnut
      if (length(subtitles) > 1 && is_percent) {
        all_cats = indicator_values(ind_results, subtitles) %>% dplyr::filter(stratifier == "Total")
        all_cats$category = all_cats$ind_subtitle
        centre = all_cats %>% dplyr::filter(ind_subtitle == fs_subtitle[1])
        titles = clean_fig_title(fs_lines[1])
        chart_title = trimws(gsub("[\r\n]+", " ", ind$table_title))
        save_figure(make_segment_doughnut(all_cats, centre$estimate[1], short_label(titles$title)), 8,
                    title = chart_title, subtitle = "", sec = sec, sub = sub,
                    shows = paste0("the share of each category (both sexes); the centre shows the percentage ",
                                   short_label(titles$title)),
                    key_values = values_text(gsub("\\s*\n\\s*", " ", all_cats$category), all_cats$estimate,
                                             all_cats$ci_low, all_cats$ci_high))
        for (j in seq_along(fs_lines)) {
          v = all_cats %>% dplyr::filter(ind_subtitle == fs_subtitle[j])
          overview_rows[[length(overview_rows) + 1]] = data.frame(
            label = first_upper(short_label(clean_fig_title(fs_lines[j])$title)), estimate = v$estimate[1])
        }
        next
      }

      # ---- One prevalence (or mean): doughnuts by sex + bars by age group
      for (j in seq_along(fs_lines)) {
        dat = add_panels(indicator_values(ind_results, fs_subtitle[j]))
        if (nrow(dat) == 0 || all(is.na(dat$estimate))) next
        titles = clean_fig_title(fs_lines[j])
        sex_dat = dat %>% dplyr::filter(panel %in% c(strat_titles[col_strat_variable[1]], "Total"))
        group_dat = dat %>% dplyr::filter(!panel %in% c(strat_titles[col_strat_variable[1]], "Total"))
        group_dat$panel = droplevels(group_dat$panel)

        if (is_percent && nrow(group_dat) > 0) {
          p = patchwork::wrap_plots(make_sex_doughnuts(sex_dat), make_group_bars(group_dat, TRUE, FALSE),
                                    ncol = 1, heights = c(1, 0.85)) +
              patchwork::plot_annotation(theme = theme(plot.background = transparent))
          height = 12
        } else if (is_percent) {
          p = make_sex_doughnuts(sex_dat); height = 6
        } else {
          p = make_group_bars(dat, FALSE); height = 8
        }
        unit = if (is_percent) "%" else ""
        save_figure(p, height, title = titles$title, subtitle = titles$subtitle, sec = sec, sub = sub,
                    shows = paste0("the estimate for both sexes, men and women (top) and by ",
                                   paste(tolower(strat_titles[setdiff(names(strat_titles), col_strat_variable[1])]),
                                         collapse = " and "), " (bottom), with 95% confidence intervals"),
                    key_values = values_text(dat$category, dat$estimate, dat$ci_low, dat$ci_high, unit))
        if (is_percent) {
          overview_rows[[length(overview_rows) + 1]] = data.frame(
            label = first_upper(short_label(titles$title)),
            estimate = (dat %>% dplyr::filter(stratifier == "Total"))$estimate[1])
        }
      }
    }
  }
}

# -----------------------------------------------------------
# Figure list and overview chart
# -----------------------------------------------------------

report_figures = do.call(rbind, fig_rows)
if (is.null(report_figures)) {
  report_figures = data.frame(figure_no = integer(0), section_title = character(0),
                              sub_section_text = character(0), title = character(0),
                              subtitle = character(0), shows = character(0),
                              key_values = character(0), emf_file = character(0), width_cm = numeric(0), height_cm = numeric(0))
}
# The figure list is a working file for script 4, so it goes to temp/
write.csv(report_figures, file.path(temp_dir, "figure_list.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")

overview = do.call(rbind, overview_rows)
if (!is.null(overview) && nrow(overview) > 0) {
  overview = overview[!is.na(overview$estimate), ]
  overview_height = 2.2 + 0.9 * nrow(overview)
  save_chart("overview_selected_risk_factors", make_overview(overview), overview_height)
}

message(nrow(report_figures), " charts saved in ", normalizePath(charts_dir), " (emf/ and png/)")
