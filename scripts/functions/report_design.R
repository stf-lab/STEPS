############################################################
## REPORT DESIGN (script 5): colours, font and page layout
############################################################
# The look of the narrative report, in one place. Most of it lives in the
# Word template templates/section_template.docx (styles: Normal, Heading
# 1-3, Caption, Source note, header and footer, page margins). What R draws
# itself (cover, chapter opener pages, tables) takes its colours, font and
# sizes from the settings below.
#
#   Cover page         full A4 in STEPS green, title in white
#   Chapter openers    full A4 in STEPS green: big chapter number, chapter
#                      title and the list of its sections
#   Content pages      A4, mirrored margins (inner 18 mm, outer 22 mm) for
#                      printing as a booklet; running header with the
#                      report title and the chapter; page number on the
#                      outer edge; a thin green bar with a chapter tab on
#                      the outer edge of the page
#   Infographic pages  full A4 pictures, no header, footer or edge bar

# -----------------------------------------------------------
# Design settings
# -----------------------------------------------------------
report_green = "#339966"      # STEPS green, the only brand colour
report_dark = "#333333"       # body text
report_grey = "#777777"       # header, footer, source lines, CIs
report_rule = "#D9D9D9"       # thin lines in tables and header
report_tint = "#EAF4EE"       # table header background (light green)
report_font = "Noto Sans"     # free font (fonts.google.com/noto/specimen/Noto+Sans)
report_font_fallback = "Calibri"   # used when Noto Sans is not installed
report_text_width = 6.69      # text width in inches (A4 minus 18 + 22 mm margins)
steps_green = report_green    # (older name, still used in script 5)

# -----------------------------------------------------------
# Function: report_font_installed
# TRUE if the font is installed on this computer (Windows font folders,
# or fontconfig elsewhere)
# -----------------------------------------------------------
report_font_installed = function(font) {
  if (.Platform$OS.type == "windows") {
    dirs = c(file.path(Sys.getenv("WINDIR"), "Fonts"),
             file.path(Sys.getenv("LOCALAPPDATA"), "Microsoft", "Windows", "Fonts"))
    files = list.files(dirs[dir.exists(dirs)])
    return(any(grepl(paste0("^", gsub(" ", "", font), "[-_.]"), files, ignore.case = TRUE)))
  }
  out = tryCatch(suppressWarnings(system2("fc-list", ":", stdout = TRUE, stderr = FALSE)),
                 error = function(e) character(0))
  any(grepl(font, out, fixed = TRUE))
}

# -----------------------------------------------------------
# Function: check_report_font
# Run by the main script at the start: a reminder in the console when Noto
# Sans is not installed. Never stops the analysis: until the font is
# installed, the report and the charts use the fallback font (Calibri).
# -----------------------------------------------------------
check_report_font = function(font = "Noto Sans", fallback = report_font_fallback) {
  if (report_font_installed(font)) return(invisible(TRUE))
  message("\nReminder: the report and its charts use the font ", font, ", which is not installed on this computer,\n",
          "so ", fallback, " is used instead. To install it (free): download it from ",
          "https://fonts.google.com/noto/specimen/Noto+Sans, unzip, and in the 'static' folder select\n",
          "NotoSans-Regular, -Bold, -Italic and -BoldItalic, right-click > Install, then restart RStudio.\n")
  invisible(FALSE)
}

# Use the fallback font when Noto Sans is missing (Word would otherwise
# pick a font of its own). The main script says how to install it.
if (!report_font_installed(report_font)) report_font = report_font_fallback

# -----------------------------------------------------------
# Function: prepare_report_template
# A copy of templates/section_template.docx (in temp/) with the report's
# short title in the running header and, if needed, the fallback font.
# Script 5 builds the section files and the combined report from it.
# -----------------------------------------------------------
prepare_report_template = function(short_title, font = report_font,
                                   template = "templates/section_template.docx",
                                   target = file.path(temp_dir, "report_template.docx")) {
  tmp = tempfile("tpl_"); dir.create(tmp)
  utils::unzip(template, exdir = tmp)
  xml_escape = function(x) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", x, fixed = TRUE), fixed = TRUE), fixed = TRUE)
  for (f in list.files(file.path(tmp, "word"), pattern = "\\.xml$", full.names = TRUE, recursive = TRUE)) {
    x = readLines(f, encoding = "UTF-8", warn = FALSE)
    y = gsub("@@REPORT_SHORT_TITLE@@", xml_escape(short_title), x, fixed = TRUE)
    if (font != "Noto Sans") y = gsub("Noto Sans", font, y, fixed = TRUE)
    if (!identical(x, y)) writeLines(enc2utf8(y), f, useBytes = TRUE)
  }
  files = list.files(tmp, recursive = TRUE, all.files = TRUE)
  if (file.exists(target)) unlink(target)
  zip::zipr(target, files, include_directories = FALSE, root = tmp, mode = "mirror")
  unlink(tmp, recursive = TRUE)
  target
}

# -----------------------------------------------------------
# Function: green_page_png
# A plain A4 page in STEPS green (1654 x 2339 px, 200 dpi), with the faint
# rings of the cover and a short white line, saved as PNG. Used behind the
# text of the cover and of the chapter opener pages.
# rule_mm: c(x, y) of the white line's top-left corner in mm (NULL = none)
# -----------------------------------------------------------
green_page_png = function(png_file, colour = report_green, rings = TRUE, ring_alpha = 0.10,
                          rule_mm = NULL) {
  px = 1654 / 210                                   # pixels per mm
  img = magick::image_draw(magick::image_blank(1654, 2339, color = colour))
  annulus = function(cx, cy, r_out, r_in) {
    a = seq(0, 2 * pi, length.out = 361)
    polygon(c(cx + r_out * cos(a), cx + r_in * cos(rev(a))) * px,
            c(cy + r_out * sin(a), cy + r_in * sin(rev(a))) * px,
            col = grDevices::rgb(1, 1, 1, ring_alpha), border = NA)
  }
  if (rings) {
    # two rings, partly off the right edge (as in the design mock-up)
    annulus(150, 160, 92, 68)
    annulus(150, 160, 42, 30)
  }
  if (!is.null(rule_mm)) {
    rect(rule_mm[1] * px, rule_mm[2] * px, (rule_mm[1] + 22) * px, rule_mm[2] * px + 5,
         col = "white", border = NA)
  }
  grDevices::dev.off()
  magick::image_write(img, png_file, format = "png")
  png_file
}

# Text on the green pages: white (or a light green for secondary text)
on_green = function(size, bold = FALSE, colour = "#FFFFFF", spacing = NULL) {
  fp_text_lite(color = colour, font.size = size, bold = bold, font.family = report_font)
}
light_on_green = "#D5EBDF"

# Paragraph settings on the green pages (the page has no margins, so the
# text is placed with left padding in points; 1 mm = 2.835 pt)
green_par = function(left_mm, top_pt = 0, bottom_pt = 0, align = "left") {
  fp_par(text.align = align, padding.left = left_mm * 2.835, padding.right = 22 * 2.835,
         padding.top = top_pt, padding.bottom = bottom_pt, line_spacing = 1)
}

# Line height of the paragraph follows its font size (officer writes an
# exact line height otherwise, which cuts big text)
auto_line_height = function(doc) {
  spacing = xml2::xml_find_first(docx_current_block_xml(doc), ".//*[local-name()='spacing']")
  if (!inherits(spacing, "xml_missing")) {
    xml2::xml_set_attr(spacing, "w:lineRule", "auto")
    xml2::xml_set_attr(spacing, "w:line", "240")
  }
  doc
}

# -----------------------------------------------------------
# Function: add_page_top_space
# An empty paragraph of an exact height at the top of a green page. (Space
# before the first paragraph of a page is dropped by some programs, an
# exact line height is not.)
# -----------------------------------------------------------
add_page_top_space = function(doc, height_pt, pos = "after") {
  doc = body_add_par(doc, "", style = "Normal", pos = pos)
  ns = c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  ppr = xml2::xml_find_first(docx_current_block_xml(doc), "./w:pPr", ns)
  xml2::xml_remove(xml2::xml_find_all(ppr, "./*[not(self::w:pStyle)]", ns))
  xml2::xml_add_child(ppr, "w:spacing", "w:before" = "0", "w:after" = "0",
                      "w:line" = round(height_pt * 20), "w:lineRule" = "exact")
  doc
}

# -----------------------------------------------------------
# Function: add_cover_page
# Cover page: a full A4 page in STEPS green with no white margins (a green
# A4 picture behind the text, in a zero-margin Word section without header
# or page number). Country, report title and survey year in big white
# type, left-aligned, as Word text so they can be edited in Word.
# Must be the first thing in the document.
# -----------------------------------------------------------
add_cover_page = function(doc, title, country, year, png_file, colour = report_green,
                          subtitle = c("Noncommunicable disease risk factors", "Survey report"),
                          kicker = "WHO STEPwise approach to NCD risk factor surveillance",
                          publisher = c(paste("Ministry of Health", country), "with technical support from WHO")) {
  green_page_png(png_file, colour = colour, rings = TRUE, rule_mm = c(22, 150))
  left = 22
  # Small line at the top
  doc = add_page_top_space(doc, 62)
  doc = body_add_fpar(doc, fpar(ftext(toupper(kicker), on_green(9, colour = light_on_green)),
                                fp_p = green_par(left))) %>% auto_line_height()
  # Country, title, year: big and bold, starting under the white line
  big = on_green(40, bold = TRUE)
  doc = body_add_fpar(doc, fpar(ftext(country, big), fp_p = green_par(left, top_pt = 345))) %>% auto_line_height()
  doc = body_add_fpar(doc, fpar(ftext(title, big), fp_p = green_par(left))) %>% auto_line_height()
  doc = body_add_fpar(doc, fpar(ftext(as.character(year), big), fp_p = green_par(left, bottom_pt = 22))) %>% auto_line_height()
  for (s in subtitle) {
    doc = body_add_fpar(doc, fpar(ftext(s, on_green(15, colour = light_on_green)), fp_p = green_par(left))) %>% auto_line_height()
  }
  # Publisher, near the bottom of the page
  for (k in seq_along(publisher)) {
    doc = body_add_fpar(doc, fpar(ftext(publisher[k], on_green(9, colour = light_on_green)),
                                  fp_p = green_par(left, top_pt = if (k == 1) 120 else 0))) %>% auto_line_height()
  }
  # The green picture behind the text, and the end of the cover's section
  add_infographic_page(doc, png_file, first_in_document = TRUE)
}

# -----------------------------------------------------------
# Function: add_chapter_opener
# A chapter's first page: full A4 in STEPS green with the chapter number
# (large), the chapter title (the real Heading 1 of the
# chapter, in white, so it is in the table of contents and the running
# header) and the list of the chapter's sections.
# items: data frame with text and level (1 = section, 2 = sub-section)
# start_section: FALSE for the first chapter after the front matter (its
# section break is already there)
# -----------------------------------------------------------
add_chapter_opener = function(doc, number, title, items = NULL, png_file, start_section = TRUE) {
  green_page_png(png_file, rings = TRUE, ring_alpha = 0.06, rule_mm = c(18, 140))
  left = 18
  if (start_section) doc = body_add_par(doc, "@@STEPS_END_TEXT_SECTION@@", pos = "after")

  # Chapter number, large, about a quarter down the page
  doc = add_page_top_space(doc, 175)
  doc = body_add_fpar(doc, fpar(ftext(as.character(number), on_green(130, bold = TRUE))))
  doc = set_green_paragraph(doc, left, before_pt = 0, after_pt = 0)

  # Chapter title: Heading 1 in white, under the white line
  doc = body_add_fpar(doc, fpar(ftext(title, on_green(34, bold = TRUE))), style = "heading 1")
  doc = set_green_paragraph(doc, left, before_pt = 48, after_pt = 26)

  # Sections of the chapter
  if (!is.null(items) && nrow(items) > 0) {
    for (k in seq_len(nrow(items))) {
      sub = items$level[k] > 1
      doc = body_add_fpar(doc, fpar(ftext(items$text[k], on_green(if (sub) 10 else 11.5, bold = !sub,
                                                                   colour = if (sub) light_on_green else "#FFFFFF"))))
      doc = set_green_paragraph(doc, left + if (sub) 6 else 0, before_pt = if (sub) 0 else 5, after_pt = 2)
    }
  }
  # Green picture behind the text, and the end of the opener's section
  add_infographic_page(doc, png_file, first_in_document = TRUE)
}

# -----------------------------------------------------------
# Function: set_green_paragraph
# Indent and spacing of the paragraph just added on a green page (no
# justification, line height follows the font size, keep with next)
# -----------------------------------------------------------
set_green_paragraph = function(doc, left_mm, before_pt = 0, after_pt = 0) {
  ns = c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  p = docx_current_block_xml(doc)
  ppr = xml2::xml_find_first(p, "./w:pPr", ns)
  if (inherits(ppr, "xml_missing")) {
    xml2::xml_add_child(p, "w:pPr", .where = 0)
    ppr = xml2::xml_find_first(p, "./w:pPr", ns)
  }
  # Keep only the style; then keepNext, spacing, ind, jc (Word's order)
  xml2::xml_remove(xml2::xml_find_all(ppr, "./*[not(self::w:pStyle)]", ns))
  style = xml2::xml_find_first(ppr, "./w:pStyle", ns)
  anchor = if (inherits(style, "xml_missing")) NULL else style
  add = function(name, ...) {
    if (is.null(anchor)) xml2::xml_add_child(ppr, name, ..., .where = 0)
    else xml2::xml_add_sibling(anchor, name, ..., .where = "after")
    anchor <<- xml2::xml_find_first(ppr, paste0("./", name), ns)
  }
  add("w:keepNext")
  add("w:spacing", "w:before" = round(before_pt * 20), "w:after" = round(after_pt * 20),
      "w:line" = "240", "w:lineRule" = "auto")
  add("w:ind", "w:left" = round(left_mm * 56.7), "w:right" = round(22 * 56.7), "w:firstLine" = "0")
  add("w:jc", "w:val" = "left")
  doc
}

# -----------------------------------------------------------
# Function: end_front_matter
# Ends the front matter (contents, foreword, executive summary ...) with a
# marker; finish_report_layout() turns it into a section with the simple
# running header (no chapter, no edge tab) and roman page numbers
# -----------------------------------------------------------
end_front_matter = function(doc) {
  body_add_par(doc, "@@STEPS_END_FRONT_SECTION@@", pos = "after")
}

# -----------------------------------------------------------
# Function: finish_report_layout
# Last step before saving the combined report:
#  - infographic, cover and chapter opener pages become full A4 sections
#    (finish_infographic_pages)
#  - the front matter gets the simple header and roman page numbers (i, ii ...)
#  - chapter 1 starts at page 1
#  - the reference list (last section) gets the simple header too
# -----------------------------------------------------------
finish_report_layout = function(doc) {
  doc = finish_infographic_pages(doc)
  body = docx_body_xml(doc)
  ns = c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main",
         r = "http://schemas.openxmlformats.org/officeDocument/2006/relationships")

  # Ids of the simple headers in the template (header3 odd, header4 even)
  rels = doc$doc_obj$relationship()$get_data()
  id_of = function(target) rels$id[basename(rels$target) == target][1]
  simple = c(default = id_of("header3.xml"), even = id_of("header4.xml"))
  use_simple_header = function(sect) {
    for (h in xml2::xml_find_all(sect, "./w:headerReference", ns)) {
      type = xml2::xml_attr(h, "w:type", ns)
      if (!is.na(simple[type])) xml2::xml_set_attr(h, "r:id", simple[[type]], ns)
    }
  }
  add_page_numbering = function(sect, ...) {
    xml2::xml_remove(xml2::xml_find_all(sect, "./w:pgNumType", ns))
    after = xml2::xml_find_first(sect, "./w:pgMar", ns)
    xml2::xml_add_sibling(after, "w:pgNumType", ..., .where = "after")
  }
  body_sect = xml2::xml_find_first(body, "/w:document/w:body/w:sectPr", ns)

  marker = xml2::xml_find_first(body, "//w:p[w:r/w:t[text()='@@STEPS_END_FRONT_SECTION@@']]", ns)
  if (!inherits(marker, "xml_missing")) {
    xml2::xml_remove(xml2::xml_find_all(marker, "./w:r", ns))
    ppr = xml2::xml_find_first(marker, "./w:pPr", ns)
    if (inherits(ppr, "xml_missing")) {
      xml2::xml_add_child(marker, "w:pPr", .where = 0)
      ppr = xml2::xml_find_first(marker, "./w:pPr", ns)
    }
    xml2::xml_add_child(ppr, body_sect)
    front = xml2::xml_find_first(ppr, "./w:sectPr", ns)
    use_simple_header(front)
    add_page_numbering(front, "w:fmt" = "lowerRoman", "w:start" = "1")
    # Chapter 1 (its opener page) starts again at page 1
    next_sect = xml2::xml_find_first(marker, "following::w:sectPr[1]", ns)
    if (!inherits(next_sect, "xml_missing")) add_page_numbering(next_sect, "w:fmt" = "decimal", "w:start" = "1")
  }
  # Reference list: simple header
  use_simple_header(body_sect)
  doc
}

# -----------------------------------------------------------
# Key findings box (one per subsection, script 5)
# -----------------------------------------------------------
# The LLM writes up to three key findings after each subsection's text (in
# the same call, from the same table), after a line "KEY FINDINGS:".
# split_key_findings() separates them from the text; key_findings_box()
# makes the box: light green, green line on the left, "KEY FINDINGS" label,
# green dots, numbers in bold. A finding quoting a number that is not in
# the subsection's text or table (or not confirmed by the R results) is highlighted in green for the authors.

key_findings_prompt = paste0(
  "\n\nAfter the narrative, write a line with only 'KEY FINDINGS:' and then up to 3 lines, each starting with '- ', ",
  "each one short sentence (at most 20 words) with one key result of this subsection and its number. ",
  "Use only numbers that appear in the narrative, written exactly as there. No other text after them.")

# -----------------------------------------------------------
# Function: split_key_findings
# Returns list(text = narrative without the findings, findings = character)
# -----------------------------------------------------------
split_key_findings = function(text) {
  parts = strsplit(text, "\\**\\s*KEY FINDINGS\\s*:?\\s*\\**", perl = TRUE)[[1]]
  if (length(parts) < 2) return(list(text = text, findings = character(0)))
  lines = trimws(strsplit(paste(parts[-1], collapse = "\n"), "\n")[[1]])
  lines = lines[grepl("^([-*•]|[0-9]+[.)])\\s+", lines)]
  findings = trimws(sub("^([-*•]|[0-9]+[.)])\\s+", "", lines))
  list(text = trimws(parts[1]), findings = head(findings[nzchar(findings)], 3))
}

# -----------------------------------------------------------
# Function: key_findings_box
# findings: up to 3 sentences; check_text: text whose numbers the findings
# may quote (others are flagged); flagged_extra: findings flagged by the
# number check against the R results; placeholder: shown (in yellow) when
# there are no findings
# -----------------------------------------------------------
key_findings_box = function(findings, check_text, label = "Key findings", flagged_extra = NULL,
                            placeholder = "[Key findings: up to three short sentences, written by the LLM when use_llm = TRUE in survey_config.R, or by the authors.]") {
  flagged = vapply(findings, function(f) length(unmatched_numbers(f, check_text)) > 0, logical(1))
  if (length(flagged_extra) == length(flagged)) flagged = flagged | flagged_extra
  # Green: a finding with a number not confirmed by R; yellow: the
  # placeholder (text the authors must write)
  flag_colour = "#00FF00"
  if (length(findings) == 0) { findings = placeholder; flagged = TRUE; flag_colour = "#FFFF00" }
  base = function(color = report_dark, ...) fp_text_lite(font.family = report_font, font.size = 10.5, color = color, ...)
  chunks = list(as_chunk(toupper(label), props = fp_text_lite(font.family = report_font, font.size = 8, bold = TRUE,
                                                               color = report_green)))
  for (k in seq_along(findings)) {
    chunks[[length(chunks) + 1]] = as_chunk("\n●  ", props = fp_text_lite(font.family = report_font, font.size = 8,
                                                                                 color = report_green))
    # numbers bold, in dark green (whole finding highlighted if flagged)
    pieces = regmatches(findings[k], gregexpr("[0-9][0-9.,–-]*%?", findings[k]), invert = NA)[[1]]
    for (p in seq_along(pieces)) {
      if (!nzchar(pieces[p])) next
      is_num = p %% 2 == 0
      props = if (is_num) base(bold = TRUE, color = "#1F6B45", shading.color = if (flagged[k]) flag_colour else "transparent")
              else base(shading.color = if (flagged[k]) flag_colour else "transparent")
      chunks[[length(chunks) + 1]] = as_chunk(pieces[p], props = props)
    }
  }
  ft = flextable(data.frame(x = "")) %>% delete_part(part = "header") %>%
    flextable::compose(j = 1, i = 1, value = do.call(as_paragraph, chunks)) %>%
    border_remove() %>%
    bg(bg = report_tint, part = "body") %>%
    border(j = 1, border.left = officer::fp_border(color = report_green, width = 3), part = "body") %>%
    padding(padding.top = 8, padding.bottom = 8, padding.left = 12, padding.right = 12, part = "body") %>%
    line_spacing(space = 1.3, part = "body") %>%
    set_table_properties(layout = "fixed") %>%
    flextable::width(j = 1, width = report_text_width)
  list(table = ft, flagged = any(flagged))
}
