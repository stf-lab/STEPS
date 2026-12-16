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
# and the headline figures (not numbered), at the top of the executive summary:
#   headline_figures.emf, six tiles with a big number, a small doughnut and
#   the values for men and women, for the key risk factors (both sexes)
#
# Output, in the survey's outputs/figures folder (the list in temp/):
#   figNN_<indicator>.emf   the chart as EMF (vector, transparent background):
#                           sharp at any size, goes straight into the Word
#                           report, and can be ungrouped and edited in Word or
#                           PowerPoint
#   figure_list.csv         number, title and key values of every figure;
#                           script 5 gives this list to the LLM so the text
#                           can cite "Figure N", and places each figure next
#                           to its text
#
# Script 5 runs this script itself if it has not been run yet.

# -----------------------------------------------------------
# Report numbers (also used by script 5 for the narrative)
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
                  pattern = "^(fig[0-9]+_.*|overview_.*|headline_figures)\\.(emf|png)$", full.names = TRUE))

chart_width_cm = 16      # fits the report page width (A4, 2.54 cm margins)

# Colours (muted blue/teal, light grey background rings)
colour_total  = "#23968a"   # both sexes
colour_men    = "#3478b5"
colour_women  = "#a8659a"
colour_groups = "#2a9d8f"   # age groups and other row stratifiers
colour_track  = "#e9ecef"   # grey ring / bar background
colour_text   = "#1f2933"
colour_muted  = "#6b7785"

# 95% CI lines on bars: TRUE = white where the line runs inside the bar and
# dark above it; FALSE = one grey line
ci_white_inside_bars = TRUE
category_colours = c("#24496b", "#3480a8", "#2a9d8f", "#5cbf95", "#e3b04b", "#d9705a", "#9b7bb5", "#8c96a3")
cascade_colours  = c("#6a9bd1", "#4fa9c9", "#3fb59f", "#8fd3a8")   # light enough for dark values on top

# Values inside bars: TRUE = dark value with a thin white outline (better
# contrast); FALSE = plain dark value
value_halo = FALSE
value_halo_width = 0.12   # outline width in mm (0.085 mm = 1 pixel in the 300 dpi PNG)

# Panel titles: the column stratifier (sex) and the row stratifiers
col_strat_title = ifelse(col_strat_variable[1] == "sex", "Sex",
                         tools::toTitleCase(col_strat_variable[1]))
strat_titles = setNames(c(col_strat_title, row_strat_variable_titles),
                        c(col_strat_variable[1], row_strat_variables))

# Transparent background, so the charts sit on any page colour
transparent = element_rect(fill = NA, colour = NA)

# Chart font: the report font (Noto Sans, or Calibri if it is not
# installed; see scripts/functions/report_design.R)
if (!exists("report_font")) source("scripts/functions/report_design.R", local = TRUE)
chart_font = report_font
# The Windows PNG device needs the font registered by name
if (.Platform$OS.type == "windows" && !chart_font %in% names(grDevices::windowsFonts())) {
  do.call(grDevices::windowsFonts, setNames(list(grDevices::windowsFont(chart_font)), chart_font))
}
# Text and labels drawn in the charts (values, CIs) use it too
update_geom_defaults("text", list(family = chart_font))
update_geom_defaults("label", list(family = chart_font))

chart_theme = theme_void(base_size = 9) +
  theme(text = element_text(colour = colour_text, family = chart_font),
        plot.background = transparent, panel.background = transparent,
        plot.margin = margin(4, 4, 4, 4))

# Save a chart as EMF (vector) with a transparent background
# Save one chart as EMF and PNG, both with a transparent background
save_chart = function(file_stub, p, height_cm) {
  p = p + theme(text = element_text(family = chart_font))   # every chart in the report font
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

# -----------------------------------------------------------
# Rounded shapes (drawn as plain polygons, so they look the same in EMF and PNG)
# -----------------------------------------------------------

# Bars with rounded corners: one polygon per bar. rx and ry are the corner
# radius across and up (in data units); top_only rounds only the value end.
rounded_bars = function(x, width, ymin, ymax, rx, ry, top_only = TRUE) {
  a = seq(0, pi / 2, length.out = 8)
  do.call(rbind, lapply(seq_along(x), function(i) {
    x0 = x[i] - width / 2
    x1 = x[i] + width / 2
    h = ymax[i] - ymin[i]
    if (is.na(h) || h <= 0) return(NULL)
    cx = min(rx, width / 2)
    cy = min(ry, if (top_only) h else h / 2)
    top = data.frame(x = c(x1 - cx + cx * cos(a), x0 + cx - cx * sin(a)),
                     y = c(ymax[i] - cy + cy * sin(a), ymax[i] - cy + cy * cos(a)))
    bottom = if (top_only) data.frame(x = c(x0, x1), y = ymin[i]) else
      data.frame(x = c(x0 + cx - cx * cos(a), x1 - cx + cx * sin(a)),
                 y = c(ymin[i] + cy - cy * sin(a), ymin[i] + cy - cy * cos(a)))
    cbind(rbind(top, bottom), bar = i)
  }))
}

# Horizontal version (bars along x, rounded at both ends)
rounded_hbars = function(y, height, xmin, xmax, rx, ry) {
  b = rounded_bars(y, height, xmin, xmax, ry, rx, top_only = FALSE)
  if (is.null(b)) return(NULL)
  data.frame(x = b$y, y = b$x, bar = b$bar)
}

# Part of a ring, clockwise from 12 o'clock, for a share (0-1) of the circle,
# with round ends. Points (x, y) for geom_polygon.
ring_arc = function(share, r_in = 0.76, r_out = 1, round_ends = TRUE, n = 120) {
  share = min(max(share, 0), 1)
  if (share == 0) return(NULL)
  half = (r_out - r_in) / 2
  r_mid = (r_in + r_out) / 2
  total = 2 * pi * share
  cap = if (round_ends && share < 1) half / r_mid else 0   # angle taken by a round end
  if (total <= 2 * cap) {
    # Too small for an arc: a dot at the start
    a = seq(0, 2 * pi, length.out = 30)
    return(data.frame(x = r_mid * sin(total / 2) + half * cos(a),
                      y = r_mid * cos(total / 2) + half * sin(a)))
  }
  t0 = cap
  t1 = total - cap
  t = seq(t0, t1, length.out = n)
  outer = data.frame(x = r_out * sin(t), y = r_out * cos(t))
  inner = data.frame(x = r_in * sin(rev(t)), y = r_in * cos(rev(t)))
  if (cap == 0) return(rbind(outer, inner))
  # Round ends: half circles around the two ends of the arc's middle line
  s = seq(0, pi, length.out = 20)
  end_cap = data.frame(x = r_mid * sin(t1) + half * sin(t1 + s), y = r_mid * cos(t1) + half * cos(t1 + s))
  start_cap = data.frame(x = r_mid * sin(t0) - half * sin(t0 + s), y = r_mid * cos(t0) - half * cos(t0 + s))
  rbind(outer, end_cap, inner, start_cap)
}

# Grey full ring (two halves that overlap a little, so no polygon with a
# hole is needed and no seam shows)
ring_track = function(r_in = 0.76, r_out = 1) {
  t1 = seq(-0.02, pi + 0.02, length.out = 90)
  t2 = seq(pi - 0.02, 2 * pi + 0.02, length.out = 90)
  rbind(data.frame(half = 1, x = c(r_out * sin(t1), r_in * sin(rev(t1))), y = c(r_out * cos(t1), r_in * cos(rev(t1)))),
        data.frame(half = 2, x = c(r_out * sin(t2), r_in * sin(rev(t2))), y = c(r_out * cos(t2), r_in * cos(rev(t2)))))
}

# 95% CI lines (vertical line with short caps) for bars at positions x.
# With ci_white_inside_bars the part inside the bar is white, the rest dark.
ci_lines = function(dat, x, half_w) {
  ok = !is.na(dat$ci_low) & !is.na(dat$ci_high)
  d = data.frame(x = x[ok], lo = dat$ci_low[ok], hi = dat$ci_high[ok], est = dat$estimate[ok])
  if (!"panel" %in% names(dat)) d$dummy = 1 else d$panel = dat$panel[ok]
  if (nrow(d) == 0) return(list())
  if (!ci_white_inside_bars) {
    seg = rbind(data.frame(d, x0 = d$x, x1 = d$x, y0 = d$lo, y1 = d$hi),
                data.frame(d, x0 = d$x - half_w, x1 = d$x + half_w, y0 = d$lo, y1 = d$lo),
                data.frame(d, x0 = d$x - half_w, x1 = d$x + half_w, y0 = d$hi, y1 = d$hi))
    return(list(geom_segment(data = seg, aes(x = x0, xend = x1, y = y0, yend = y1),
                             linewidth = 0.3, colour = colour_muted, inherit.aes = FALSE)))
  }
  inside_top = pmin(d$hi, d$est)
  outside_bottom = pmax(d$lo, d$est)
  seg = rbind(
    data.frame(d, x0 = d$x, x1 = d$x, y0 = d$lo, y1 = inside_top, line = "white")[d$lo < d$est, ],
    data.frame(d, x0 = d$x, x1 = d$x, y0 = outside_bottom, y1 = d$hi, line = colour_text)[d$hi > d$est, ],
    data.frame(d, x0 = d$x - half_w, x1 = d$x + half_w, y0 = d$lo, y1 = d$lo,
               line = ifelse(d$lo < d$est, "white", colour_text)),
    data.frame(d, x0 = d$x - half_w, x1 = d$x + half_w, y0 = d$hi, y1 = d$hi,
               line = ifelse(d$hi < d$est, "white", colour_text)))
  list(geom_segment(data = seg, aes(x = x0, xend = x1, y = y0, yend = y1, colour = line),
                    linewidth = 0.4, inherit.aes = FALSE),
       scale_colour_identity())
}

# Bar values in large bold: inside the top of the bar (on a box in
# the bar's colour that hides the CI line there) when the bar is tall enough,
# otherwise above the upper end of the CI line. y_range = top of the axis;
# min_share = share of it a bar needs to hold its value inside.
bar_values = function(dat, labels, y_range, min_share, panel_height_mm) {
  dat$value_label = labels
  # Inside the bar the value goes just under the top of the bar, or under
  # the lower end of the CI line when that is lower, so the whole CI line
  # (both end marks) stays visible
  # (a small gap under it, as Word may draw the text a little larger)
  dat$inside_y = pmin(dat$estimate, dat$ci_low, na.rm = TRUE) - 0.025 * y_range
  dat$inside = !is.na(dat$estimate) & dat$inside_y >= min_share * y_range
  dat$above_y = pmax(dat$ci_high, dat$estimate, na.rm = TRUE)
  # Dark text inside the bar, white only on dark bars (such as navy) where
  # dark text would not read
  rgb = grDevices::col2rgb(dat$bar_colour) / 255
  dat$dark_bar = (0.299 * rgb[1, ] + 0.587 * rgb[2, ] + 0.114 * rgb[3, ]) < 0.35
  inside_label = function(rows, text_colour)
    geom_label(data = dat[rows, ], aes(y = inside_y, label = value_label, fill = bar_colour),
               vjust = 1.15, size = 3.8, fontface = "bold", colour = text_colour, label.size = 0,
               label.padding = unit(0.1, "lines"), label.r = unit(0.05, "lines"))
  # Optional thin white outline around dark values inside the bars: the
  # value drawn in white, shifted a little in 24 directions, under the dark
  # value (plain text, so it looks the same in EMF and PNG)
  halo = list()
  rows = dat$inside & !dat$dark_bar
  if (value_halo && any(rows)) {
    box = dat[rows, ]
    halo = list(geom_label(data = box, aes(y = inside_y, label = value_label, fill = bar_colour),
                           vjust = 1.15, size = 3.8, fontface = "bold", colour = NA, label.size = 0,
                           label.padding = unit(0.1, "lines"), label.r = unit(0.05, "lines")))
    # Outline width from mm to plot units: about 150 mm across for all bars,
    # panel_height_mm from the bottom to the top of the bars
    dx = value_halo_width / (150 / (nrow(dat) + 0.6))
    dy = value_halo_width / panel_height_mm * y_range
    for (a in seq(0, 2 * pi, length.out = 25)[-25]) {
      halo[[length(halo) + 1]] = geom_text(data = box, aes(y = inside_y, label = value_label),
        vjust = 1.4, size = 3.8, fontface = "bold", colour = "white",
        position = position_nudge(x = dx * cos(a), y = dy * sin(a)))
    }
    halo[[length(halo) + 1]] = geom_text(data = box, aes(y = inside_y, label = value_label),
      vjust = 1.4, size = 3.8, fontface = "bold", colour = colour_text)
  }
  list(
    if (value_halo) NULL else inside_label(rows, colour_text),
    halo,
    inside_label(dat$inside & dat$dark_bar, "white"),
    geom_text(data = dat[!dat$inside, ], aes(y = above_y, label = value_label),
              vjust = -0.45, size = 3.8, fontface = "bold", colour = colour_text))
}

# Bars with 95% CI by row stratifier (age group ...); also used alone for
# means and medians
make_group_bars = function(dat, is_percent, show_axis_title = TRUE) {
  unit = if (is_percent) "%" else ""
  y_top = max(c(dat$estimate, dat$ci_high), na.rm = TRUE)
  # Bar shapes with rounded tops, at each bar's position within its panel
  dat = dat %>% group_by(panel) %>% mutate(pos = match(category, unique(category))) %>% ungroup()
  shapes = rounded_bars(dat$pos, 0.62, rep(0, nrow(dat)), dat$estimate, rx = 0.07, ry = y_top * 0.04)
  shapes$panel = dat$panel[shapes$bar]
  shapes$bar_colour = dat$bar_colour[shapes$bar]
  ggplot(dat, aes(x = category, y = estimate)) +
    geom_blank() +
    geom_polygon(data = shapes, aes(x = x, y = y, group = bar, fill = bar_colour)) +
    ci_lines(dat, dat$pos, 0.075) +
    bar_values(dat, pct(dat$estimate, unit), y_top * 1.25, min_share = 0.24, panel_height_mm = 30) +
    facet_grid(. ~ panel, scales = "free_x", space = "free_x", switch = "x") +
    scale_fill_identity() +
    scale_y_continuous(limits = c(0, y_top * 1.25), expand = expansion(mult = c(0, 0))) +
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
  # Grey ring with the value as a coloured arc with round ends
  track = do.call(rbind, lapply(seq_len(nrow(dat)), function(i) cbind(ring_track(), strip = dat$strip[i])))
  track$group = paste(track$strip, track$half)
  arcs = do.call(rbind, lapply(seq_len(nrow(dat)), function(i) {
    a = ring_arc(dat$estimate[i] / 100)
    if (is.null(a)) NULL else cbind(a, strip = dat$strip[i], bar_colour = dat$bar_colour[i])
  }))
  p = ggplot(dat) +
    geom_polygon(data = track, aes(x = x, y = y, group = group), fill = colour_track)
  if (!is.null(arcs)) p = p + geom_polygon(data = arcs, aes(x = x, y = y, group = strip, fill = bar_colour))
  p +
    geom_text(aes(x = 0, y = 0, label = pct(estimate)), size = 5.2, fontface = "bold", colour = colour_text) +
    coord_fixed(xlim = c(-1.05, 1.05), ylim = c(-1.05, 1.05)) +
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
  shapes = rounded_bars(seq_len(nrow(dat)), 0.72, rep(0, nrow(dat)), dat$estimate, rx = 0.07, ry = 4)
  shapes$bar_colour = dat$bar_colour[shapes$bar]
  ggplot(dat, aes(x = category, y = estimate)) +
    geom_blank() +
    geom_polygon(data = shapes, aes(x = x, y = y, group = bar, fill = bar_colour)) +
    ci_lines(dat, seq_len(nrow(dat)), 0.06) +
    bar_values(dat, ifelse(dat$estimate == 100, "100%", pct(dat$estimate)), 115, min_share = 0.14, panel_height_mm = 50) +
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

# Break a long label over lines of about 14 characters
wrap_label = function(x) vapply(x, function(v) paste(strwrap(v, width = 14), collapse = "\n"), "")

# Labels for the people who drop out of the cascade: "Not previously diagnosed" ...
not_label = function(x) paste("Not", paste0(tolower(substr(x, 1, 1)), substr(x, 2, nchar(x))))

# Cascade steps as nested shares of everyone with the condition (each step
# can be no larger than the one before)
nested_steps = function(dat) {
  est = pmin(pmax(dat$estimate, 0), 100)
  for (k in seq_along(est)[-1]) est[k] = min(est[k], est[k - 1])
  est
}

# Care cascade as a flow (Sankey) diagram: everyone with the condition splits
# into diagnosed / not diagnosed, the diagnosed into treated / not treated,
# the treated into controlled / not controlled
make_cascade_sankey = function(dat, condition) {
  est = nested_steps(dat)
  n = length(est)
  gap = 9                                   # space between the two boxes of a column
  node_w = 0.07                             # half the width of a box
  # Boxes: column, top and bottom (from the top, 0 = top), label, main path or not
  nodes = data.frame(col = 1, top = 0, bottom = 100, main = TRUE,
                     label = paste0(wrap_label(first_upper(condition)), "\n100%"))
  flows = NULL
  prev_top = 0
  prev_size = 100
  for (k in seq_len(n)) {
    yes = est[k]
    no = prev_size - yes
    yes_top = prev_top
    no_top = prev_top + yes + gap
    nodes = rbind(nodes,
      data.frame(col = k + 1, top = yes_top, bottom = yes_top + yes, main = TRUE,
                 label = paste0(wrap_label(dat$category[k]), "\n", pct(est[k]),
                                ifelse(is.na(dat$ci_low[k]), "", paste0("\n", ci_text(dat$ci_low[k], dat$ci_high[k]))))),
      data.frame(col = k + 1, top = no_top, bottom = no_top + no, main = FALSE,
                 label = paste0(wrap_label(not_label(dat$category[k])), "\n", pct(no))))
    # Flows leave the previous main box: top part goes on, bottom part drops out
    flows = rbind(flows,
      data.frame(id = 2 * k - 1, from_col = k, s_top = prev_top, s_bottom = prev_top + yes,
                 t_top = yes_top, t_bottom = yes_top + yes, main = TRUE),
      data.frame(id = 2 * k, from_col = k, s_top = prev_top + yes, s_bottom = prev_top + prev_size,
                 t_top = no_top, t_bottom = no_top + no, main = FALSE))
    prev_size = yes
  }
  # Ribbon shapes: smooth S-curves between the boxes
  t = seq(0, 1, length.out = 40)
  s = t * t * (3 - 2 * t)
  ribbons = do.call(rbind, lapply(seq_len(nrow(flows)), function(i) {
    f = flows[i, ]
    x = f$from_col + node_w + t * (1 - 2 * node_w)
    data.frame(id = f$id, main = f$main,
               x = c(x, rev(x)),
               y = -c(f$s_top + (f$t_top - f$s_top) * s, rev(f$s_bottom + (f$t_bottom - f$s_bottom) * s)))
  }))
  nodes$fill = ifelse(nodes$main, cascade_colours[pmin(nodes$col, length(cascade_colours))], "#c5ccd3")
  ribbons$fill = ifelse(ribbons$main, "#2a9d8f", "#c5ccd3")
  ggplot() +
    geom_polygon(data = ribbons, aes(x = x, y = y, group = id, fill = fill), alpha = 0.35) +
    geom_rect(data = nodes, aes(xmin = col - node_w, xmax = col + node_w, ymin = -bottom, ymax = -top, fill = fill)) +
    # Labels right of each box (left of the first one)
    geom_text(data = nodes, aes(x = ifelse(col == 1, col - node_w - 0.04, col + node_w + 0.04),
                                y = -(top + bottom) / 2, label = label, hjust = ifelse(col == 1, 1, 0)),
              size = 2.6, lineheight = 0.9, colour = colour_text) +
    scale_fill_identity() +
    scale_x_continuous(limits = c(0.2, n + 1.75), expand = expansion(0)) +
    scale_y_continuous(expand = expansion(mult = c(0.02, 0.02))) +
    chart_theme
}

# Rounded rectangle (corner radius rx across, ry up) as polygon points
rounded_rect = function(xmin, xmax, ymin, ymax, rx, ry, id) {
  rx = min(rx, (xmax - xmin) / 2)
  ry = min(ry, (ymax - ymin) / 2)
  a = seq(0, pi / 2, length.out = 10)
  data.frame(id = id,
             x = c(xmax - rx + rx * cos(a), xmin + rx - rx * sin(a), xmin + rx - rx * cos(a), xmax - rx + rx * sin(a)),
             y = c(ymax - ry + ry * sin(a), ymax - ry + ry * cos(a), ymin + ry - ry * sin(a), ymin + ry - ry * cos(a)))
}

# Care cascade as a descending funnel: one centred rounded bar per step,
# each as wide as its share of everyone with the condition
make_cascade_funnel = function(dat, condition) {
  est = c(100, nested_steps(dat))
  labels = c(first_upper(condition), dat$category)
  ci = c("", ci_text(dat$ci_low, dat$ci_high))
  n = length(est)
  bar_h = 0.62
  y = rev(seq_len(n))                          # first step on top
  bars = do.call(rbind, lapply(seq_len(n), function(i)
    rounded_rect(-est[i] / 2, est[i] / 2, y[i] - bar_h / 2, y[i] + bar_h / 2, rx = 2.2, ry = 0.12, id = i)))
  bars$fill = cascade_colours[pmin(bars$id, length(cascade_colours))]
  # Light funnel shape joining each bar to the next
  joins = do.call(rbind, lapply(seq_len(n - 1), function(i)
    data.frame(id = i, x = c(-est[i] / 2, est[i] / 2, est[i + 1] / 2, -est[i + 1] / 2),
               y = c(y[i] - bar_h / 2, y[i] - bar_h / 2, y[i + 1] + bar_h / 2, y[i + 1] + bar_h / 2))))
  text_dat = data.frame(y = y, label = labels, value = c("100%", pct(est[-1])), ci = ci, inside = est >= 14)
  ggplot() +
    geom_polygon(data = joins, aes(x = x, y = y, group = id), fill = colour_track) +
    geom_polygon(data = bars, aes(x = x, y = y, group = id, fill = fill)) +
    geom_text(data = text_dat, aes(x = -53, y = y, label = label), hjust = 1, size = 3.1, colour = colour_text) +
    geom_text(data = text_dat[text_dat$inside, ], aes(x = 0, y = y, label = value),
              size = 3.4, fontface = "bold", colour = colour_text) +
    geom_text(data = text_dat[!text_dat$inside, ], aes(x = 0, y = y + bar_h / 2 + 0.02, label = value),
              vjust = 0, size = 3.4, fontface = "bold", colour = colour_text) +
    geom_text(data = text_dat, aes(x = 53, y = y, label = ci), hjust = 0, size = 2.7, colour = colour_muted) +
    scale_fill_identity() +
    scale_x_continuous(limits = c(-100, 100), expand = expansion(0)) +
    scale_y_continuous(limits = c(0.5, n + 0.5), expand = expansion(0)) +
    chart_theme
}

# Overview: one progress bar per risk factor (both sexes)
make_overview = function(dat) {
  dat = dat %>% mutate(label = factor(label, levels = rev(label)))
  # Progress bars with round ends: grey track to 100, value on top
  ypos = as.numeric(dat$label)
  track = rounded_hbars(ypos, 0.32, rep(0, nrow(dat)), rep(100, nrow(dat)), rx = 1.2, ry = 0.16)
  value = rounded_hbars(ypos, 0.32, rep(0, nrow(dat)), pmax(dat$estimate, 2.4), rx = 1.2, ry = 0.16)
  ggplot(dat, aes(y = label)) +
    geom_blank() +
    geom_polygon(data = track, aes(x = x, y = y, group = bar), fill = colour_track) +
    geom_polygon(data = value, aes(x = x, y = y, group = bar), fill = colour_total) +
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

# -----------------------------------------------------------
# Headline figures for the executive summary (not numbered)
# -----------------------------------------------------------

# Which indicators get a tile, in this order: the first match of each line
# (pattern on the fact sheet label, label printed on the tile). The first
# six found are shown; if fewer than six are found, other fact sheet
# percentages fill the free tiles.
headline_choices = data.frame(
  pattern = c("^currently smoke tobacco$|^current tobacco use|^currently use tobacco",
              "^hypertension|raised blood pressure",
              "^diabetes|raised blood glucose",
              "less than 5 servings|fruit and/or vegetables",
              "^overweight|^obese",
              "insufficient physical activity",
              "heavy episodic drinking|^currently drink"),
  label = c("currently smoke tobacco",
            "have raised blood pressure",
            "have raised blood glucose",
            "eat less than 5 fruit/veg servings a day",
            "are overweight or obese",   # "are obese" when only obesity is in the fact sheet
            "are insufficiently physically active",
            NA),         # "drink heavily on occasion" or "currently drink"
  stringsAsFactors = FALSE)
headline_colours = c("#2a9d8f", "#3478b5", "#8a6bb0", "#c0912a", "#d9705a", "#24496b")

# One candidate tile from the numbers of one indicator category (after
# add_panels): both sexes, men and women
headline_row = function(label, dat) {
  men_women = c("Men", "Male", "Males", "Women", "Female", "Females")
  is_sex = dat$stratifier == col_strat_variable[1]
  value_of = function(cats) {
    v = dat$estimate[is_sex & as.character(dat$category) %in% cats]
    if (length(v) == 0) NA else v[1]
  }
  total = dat[dat$stratifier == "Total", ]
  if (nrow(total) == 0 || is.na(total$estimate[1])) return(NULL)
  data.frame(label = label, estimate = total$estimate[1], ci_low = total$ci_low[1], ci_high = total$ci_high[1],
             men = value_of(men_women[1:3]), women = value_of(men_women[4:6]), stringsAsFactors = FALSE)
}

# Pick the tiles: the indicators in headline_choices first, then others
pick_headlines = function(cands, n = 6) {
  if (is.null(cands) || nrow(cands) == 0) return(NULL)
  cands = cands[!duplicated(cands$label), ]
  picked = NULL
  for (k in seq_len(nrow(headline_choices))) {
    hit = which(grepl(headline_choices$pattern[k], cands$label, ignore.case = TRUE))
    hit = setdiff(hit, picked$row)
    if (length(hit) == 0) next
    # Overweight (BMI >= 25, includes obesity) before obese; heavy drinking before current drinking
    hit = hit[order(!grepl("^overweight|heavy episodic", cands$label[hit], ignore.case = TRUE))]
    tile_label = headline_choices$label[k]
    if (k == 5) tile_label = ifelse(grepl("^overweight", cands$label[hit[1]], ignore.case = TRUE),
                                    "are overweight or obese", "are obese")
    if (k == 7) tile_label = ifelse(grepl("heavy episodic", cands$label[hit[1]], ignore.case = TRUE),
                                    "engage in heavy episodic drinking", "currently drink alcohol")
    picked = rbind(picked, data.frame(row = hit[1], tile_label = tile_label))
  }
  # Fill free tiles with other fact sheet percentages, in report order
  for (r in setdiff(seq_len(nrow(cands)), picked$row)) {
    picked = rbind(picked, data.frame(row = r, tile_label = tolower(cands$label[r])))
  }
  picked = head(picked, n)
  out = cands[picked$row, ]
  out$tile_label = picked$tile_label
  out
}

# Tiles in rows of three, each: coloured line on top, big value with a small
# doughnut beside it, label in bold, values for men and women in grey.
# Drawn in centimetres (1 data unit = 1 cm), so text and rings keep their size.
make_headline = function(dat) {
  n = nrow(dat)
  n_col = 3
  n_row = ceiling(n / n_col)
  gap = 0.6
  tile_w = (chart_width_cm - gap * (n_col - 1)) / n_col
  row_h = 3.6
  height = n_row * row_h
  dat$col = (seq_len(n) - 1) %% n_col
  dat$row = (seq_len(n) - 1) %/% n_col
  dat$x0 = dat$col * (tile_w + gap)
  dat$top = height - dat$row * row_h - 0.1
  dat$colour = rep(headline_colours, length.out = n)
  dat$label_wrapped = stringr::str_wrap(dat$tile_label, 32)
  dat$label_lines = lengths(strsplit(dat$label_wrapped, "\n"))
  dat$sub = ifelse(!is.na(dat$men) & !is.na(dat$women),
                   paste0("Men ", pct(dat$men), " \u00b7 Women ", pct(dat$women)),
                   ci_text(dat$ci_low, dat$ci_high))
  # Small doughnut at the right end of the value line
  ring_r = 0.62
  ring_x = dat$x0 + tile_w - ring_r - 0.05
  ring_y = dat$top - 0.95
  rings = do.call(rbind, lapply(seq_len(n), function(i) {
    tr = ring_track(r_in = 0.7, r_out = 1)
    tr$id = paste0("t", i, "_", tr$half); tr$fill = colour_track
    a = ring_arc(dat$estimate[i] / 100, r_in = 0.7, r_out = 1)
    if (!is.null(a)) { a$id = paste0("a", i); a$fill = dat$colour[i]; a$half = NA }
    r = rbind(tr, a)
    r$x = ring_x[i] + r$x * ring_r; r$y = ring_y[i] + r$y * ring_r
    r
  }))
  rules = data.frame(xmin = dat$x0, xmax = dat$x0 + tile_w, ymin = dat$top - 0.07, ymax = dat$top, fill = dat$colour)
  ggplot() +
    geom_rect(data = rules, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, fill = fill)) +
    geom_polygon(data = rings[grepl("^t", rings$id), ], aes(x = x, y = y, group = id, fill = fill)) +
    geom_polygon(data = rings[grepl("^a", rings$id), ], aes(x = x, y = y, group = id, fill = fill)) +
    geom_text(data = dat, aes(x = x0, y = top - 0.95, label = pct(estimate), colour = colour),
              hjust = 0, vjust = 0.5, size = 8.2, fontface = "bold") +
    geom_text(data = dat, aes(x = x0, y = top - 1.75, label = label_wrapped),
              hjust = 0, vjust = 1, size = 3.1, fontface = "bold", lineheight = 0.95, colour = colour_text) +
    geom_text(data = dat, aes(x = x0, y = top - 1.85 - 0.42 * label_lines, label = sub),
              hjust = 0, vjust = 1, size = 2.7, colour = colour_muted) +
    scale_fill_identity() + scale_colour_identity() +
    coord_fixed(xlim = c(0, chart_width_cm), ylim = c(0, height), expand = FALSE) +
    chart_theme + theme(plot.margin = margin(0, 0, 0, 0))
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
headline_rows = list()   # candidates for the headline figures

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
        save_figure(make_cascade(cascade, condition), 6.5,
                    title = paste0("Care cascade among people with ", condition),
                    subtitle = "", sec = sec, sub = sub,
                    shows = paste0("among people with ", condition,
                                   " (100%), the percentage diagnosed, on treatment and controlled, both sexes, with 95% confidence intervals"),
                    key_values = values_text(cascade$category, cascade$estimate, cascade$ci_low, cascade$ci_high))
        # The same cascade drawn two other ways: a flow (Sankey) diagram for
        # blood pressure and a descending funnel for diabetes
        if (grepl("hypertension|blood pressure", condition, ignore.case = TRUE)) {
          save_figure(make_cascade_sankey(cascade, condition), 9.5,
                      title = paste0("Care cascade among people with ", condition, " (flow diagram)"),
                      subtitle = "", sec = sec, sub = sub,
                      shows = paste0("how people with ", condition,
                                     " split at each step: diagnosed or not, on treatment or not, controlled or not (both sexes)"),
                      key_values = values_text(cascade$category, cascade$estimate, cascade$ci_low, cascade$ci_high))
        }
        if (grepl("diabetes|glucose", condition, ignore.case = TRUE)) {
          save_figure(make_cascade_funnel(cascade, condition), 7,
                      title = paste0("Care cascade among people with ", condition, " (funnel)"),
                      subtitle = "", sec = sec, sub = sub,
                      shows = paste0("among people with ", condition,
                                     " (100%), the shrinking share diagnosed, on treatment and controlled (both sexes)"),
                      key_values = values_text(cascade$category, cascade$estimate, cascade$ci_low, cascade$ci_high))
        }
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
          headline_rows[[length(headline_rows) + 1]] = headline_row(
            first_upper(short_label(clean_fig_title(fs_lines[j])$title)),
            add_panels(indicator_values(ind_results, fs_subtitle[j])))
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
                                    ncol = 1, heights = c(1, 1)) +
              patchwork::plot_annotation(theme = theme(plot.background = transparent))
          height = 8.5
        } else if (is_percent) {
          p = make_sex_doughnuts(sex_dat); height = 4.5
        } else {
          p = make_group_bars(dat, FALSE); height = 6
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
          headline_rows[[length(headline_rows) + 1]] = headline_row(first_upper(short_label(titles$title)), dat)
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
# The figure list is a working file for script 5, so it goes to temp/
write.csv(report_figures, file.path(temp_dir, "figure_list.csv"), row.names = FALSE,
          fileEncoding = "UTF-8")

overview = do.call(rbind, overview_rows)
if (!is.null(overview) && nrow(overview) > 0) {
  overview = overview[!is.na(overview$estimate), ]
  overview_height = 2.2 + 0.9 * nrow(overview)
  save_chart("overview_selected_risk_factors", make_overview(overview), overview_height)
}

# Headline figures for the executive summary (script 5 puts the chart at the
# top of the summary; its values and size are in temp/headline_figures.csv)
headlines = pick_headlines(do.call(rbind, headline_rows))
unlink(file.path(temp_dir, "headline_figures.csv"))
if (!is.null(headlines) && nrow(headlines) > 0) {
  headline_height = ceiling(nrow(headlines) / 3) * 3.6
  save_chart("headline_figures", make_headline(headlines), headline_height)
  write.csv(data.frame(headlines[, c("tile_label", "estimate", "ci_low", "ci_high", "men", "women")],
                       emf_file = "headline_figures.emf", width_cm = chart_width_cm, height_cm = headline_height),
            file.path(temp_dir, "headline_figures.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}

message(nrow(report_figures), " charts saved in ", normalizePath(charts_dir), " (emf/ and png/)")
