############################################################
## SCRIPT FOR GENERATING REPORT NARRATIVE PER SECTION BASED
## ON SINGLE/CURRENT SURVEY ROUND
############################################################

# -----------------------------------------------------------
# Report numbers and numbered charts
# -----------------------------------------------------------
# Script 3b computes the report numbers (rev_comp_indicator_results) and
# draws the numbered charts (report_figures, outputs/figures). Run it here
# if it has not been run in this session.
if (!exists("rev_comp_indicator_results") || !exists("report_figures")) {
  source("scripts/3b_report_charts.R", local = TRUE)
}

# -----------------------------------------------------------
# Report structure (front matter and opening chapters)
# -----------------------------------------------------------
# The combined report is built in this order:
#   cover page (report title, country, year; full A4 in STEPS green)
#   table of contents (a Word field: Word offers to update it on opening)
#   front_matter_pages   one page each, title only, for the team to write
#   executive summary    one page, drafted by the LLM from the findings
#                        text it wrote for the result chapters below
#   intro_chapters       numbered chapters, title only (1., 2., 3.)
#   result chapters      one per section of the input matrix, numbered on
#                        after the intro chapters (4., 5., ...)
#   reference list
# To add, remove or rename a title-only page or chapter, edit these lists.
front_matter_pages = c("Foreword", "Acknowledgements")
intro_chapters = c("Introduction", "WHO STEPS Survey", "Survey Methodology")
toc_levels = 2              # heading levels listed in the table of contents
steps_green = "#339966"     # cover page colour (same green as the fact sheet)

# Report title on the cover: report_title in survey_config.R, or
# "STEPS Survey" when that is empty. The country and the survey year are
# printed under the title on their own lines, so the title need not repeat them.
if (!exists("report_title") || !nzchar(report_title)) {
  report_title = "STEPS Survey"
}

# Full-page infographics made by script 5 (outputs/infographics); none if
# script 5 has not been run or Excel was not available
if (!exists("infographic_pages")) infographic_pages = NULL

# -----------------------------------------------------------
# Cleaning the report sections folder before generating new sections
# -----------------------------------------------------------

# Path to the folder where the section files are saved. They are only
# building blocks of the combined report, so they go to temp/, not outputs/
folder_path = file.path(temp_dir, "report sections")
dir.create(folder_path, showWarnings = FALSE, recursive = TRUE)

# List all existing files and subfolders
contents = list.files(folder_path, full.names = TRUE)

# Delete all existing contents to avoid duplication
unlink(contents, recursive = TRUE)

####
# Call function that translates report headers if needed
translated_header_fn()

########
# Initialize loop variables
i = NULL
sect_no = 1
table_no = 0                # tables are numbered through the report: Table 1, 2, ...
#all_references = NULL
all_background_texts = NULL
all_findings_texts = NULL   # findings text the LLM writes, for the executive summary

# Passages that need a person (highlighted in yellow in the report) are
# listed here and printed at the end, so the authors know where to look
attention_items = data.frame(chapter = character(0), part = character(0))
note_attention = function(chapter, part, text, always = FALSE) {
  if (always || text_needs_attention(text)) {
    attention_items <<- rbind(attention_items, data.frame(chapter = chapter, part = part))
  }
}

# Added to every LLM prompt: no remarks about itself or missing data
no_meta_text = paste0(
  "\nNever write about yourself, the task, or missing or incomplete data (for example 'I cannot', ",
  "'not provided', 'please provide'), and never write placeholders in square brackets. ",
  "Write only report text about what the data show.")
# -----------------------------------------------------------
# Loop through each report section to generate narrative reports
# -----------------------------------------------------------
for(i in unique(reporting_matrix$section_title))
{
  
  ### Subset computed results for this section
  section_data_tables = rev_comp_indicator_results %>% dplyr::filter(section_title == i) %>%
    dplyr::select(-background_text)
  
  ## Extract metadata for this section from reporting matrix
  sec_report_matrix = reporting_matrix %>% dplyr::filter(section_title == i)%>% arrange(order_ind)
  
  ##
  bacground_text = unique(sec_report_matrix$background)[1]
  survey_measures = unique(sec_report_matrix$survey_measures)[1]
  
  ##---------------------------------------------------------
  ## Adjust background text using LLM to include statistics
  ##---------------------------------------------------------
  
  adj_background_text = llm_wrapper_connect(
    paste0("Adjust the following text, adding critical mortality-related statistics in the background for ",
           country, ": ", bacground_text,
           ". Mortality-rated statistics should preferably derive from WHO. 
           Do not include any prevalence statistics since these are presented later in the text. 
           Just provide the output without any notes, explanations, introductions, or extra words. 
           Insert academic style references within the text, but do not list them.", no_meta_text))
  #
  all_background_texts = c(all_background_texts,adj_background_text)

  ##---------------------------------------------------------
  ## Adjust survey measures text to include country name
  ##---------------------------------------------------------
  
  adj_survey_measures = llm_wrapper_connect(
    paste0("Insert the country name into the following text without changing it. ",
           "Output only the result: ", survey_measures,
           " Country name is: ", country,
           ". Just provide the output without any notes, explanations, introductions, or extra words.")
  )
  
  # ---------------------------------------------------------
  # Translation step if report language is not English
  # ---------------------------------------------------------
  
  if(language!='english')
  {
    ## Translate background and measures text
    translated_background_text = llm_translate(adj_background_text)
    translated_survey_measures = llm_translate(adj_survey_measures)
    
    # Translate references
    # refs = paste(capture.output(write.csv(reference_list, row.names=FALSE)), collapse="\n")
    # translated_ref = llm_translate(refs)
    # translated_ref = unlist(strsplit(translated_ref, "\n"))[-1]
    
    ## Translate section header
    translated_section_header = llm_translate(i)
    
  }else{
    
    # Use original English text
    translated_background_text = adj_background_text
    translated_survey_measures = adj_survey_measures
    translated_section_header = i
    #translated_ref = reference_list
  }
  
  ###-------------------------------------------------------
  ### Formatting survey measures text for bullet display
  ###-------------------------------------------------------
  
  text_parts = str_split(translated_survey_measures, "•")[[1]]
  
  # Introductory paragraph before bullets
  intro_text = str_trim(text_parts[1])
  
  # Bullet points
  bullet_items = text_parts[-1] %>% str_trim()
  
  ###
  # Create Word document from template and populate sections
  # (add_text_paragraph highlights placeholders and remarks of the LLM
  # about itself or missing data in yellow)
  # (add_caption_style: Word's caption style, for the live figure/table numbers)
  sec_doc = officer::read_docx('templates/section_template.docx') %>% add_caption_style() %>%
    body_add_par(translated_section_header,   style = "heading 1", pos = 'on') %>%
    body_add_par(translated_background_header, style = "heading 2") %>%
    add_text_paragraph(translated_background_text) %>%
    body_add_par(translated_measures_header,   style = "heading 2")%>%
    add_text_paragraph(intro_text)
  note_attention(i, translated_background_header, translated_background_text)
  note_attention(i, translated_measures_header, c(intro_text, bullet_items))

  # Add survey measures bullet points
  for (item in bullet_items) {
    sec_doc = sec_doc %>% add_text_paragraph(item, style = "bullet")
  }
  
  # Add findings section header
  sec_doc = sec_doc %>% body_add_par(translated_findings_header,   style = "heading 2")
  
  ##
  # Extract subsection titles
  sub_sec_titles = unique(sec_report_matrix$sub_section_text)
  
  j = NULL
  
  # ---------------------------------------------------------
  # Loop through subsections within each section
  # ---------------------------------------------------------
  
  for(j in sub_sec_titles)
  {
    
    # Subset reporting matrix for this subsection
    sub_sec_report_matrix = sec_report_matrix %>% 
      dplyr::filter(sub_section_text == j)
    
    sub_sec_tab = (sub_sec_report_matrix %>% 
                     arrange(table_order))$arrange_num
    
    ##
    # Extract subsection data tables
    sub_section_data_tables = section_data_tables %>% 
      dplyr::filter(sub_section_text == j)%>%
      dplyr::select(-c(arrange_num,sub_section_text))
    
    #### Cleaning dataframe to reduce token usage in LLM prompts
    cols_clean = c("sect","grp_tab_title", "ind_subtitle", "stratifier")
    
    ##
    sub_section_data_tables[cols_clean] = lapply(sub_section_data_tables[cols_clean], 
                                                 blank_consecutive_duplicates)    
    
    ## Further cleaning
    sub_section_data_tables = sub_section_data_tables %>%
      mutate(p_value = ifelse(stratifier!='',p_value,NA),
             significance = ifelse(stratifier!='',significance,NA))
    
    ## Remove significance columns if not required
    subset_names = c(grep('ci_high|ci_low',names(sub_section_data_tables), v=T),
                     'p_value','significance')
    
    if(report_signf == 'No'){
      sub_section_data_tables = sub_section_data_tables %>% 
        dplyr::select(-all_of(subset_names))
      }
    
    ##
    # Convert table to CSV text to reduce prompt size
    all_tables_text = paste(capture.output(write.csv(sub_section_data_tables, row.names=FALSE)), collapse="\n")
    
    #
    sample_narration = na.omit(unique(sub_sec_report_matrix$text_example)[1])
    #
    prompt1 = paste0(
      "You are provided with the following tables:\n\n",
      all_tables_text, "\n\n",
      "Below is an example of how a similar section was written:\n\n",
      sample_narration, "\n\n",
      
      "Task:\n",
      "Write a report-ready narrative summary for this section for ", country,
      " in ", language, ". The narrative should synthesise the findings across all tables, ",
      "identify the most important messages, and explain what the results show rather than simply listing numbers.\n\n",
      
      "Instructions:\n",
      "1. Use the example narration as a guide for structure, tone, level of detail, and reporting style, ",
      "but do not copy its wording unless appropriate.\n",
      
      "2. Critically review all tables before writing. Identify the most important findings, patterns, ",
      "differences, and trends, and prioritise these in the narrative. Do not describe every number or table unnecessarily.\n",
      
      "3. Begin with the overall estimate or population-level finding before presenting subgroup or stratified results. ",
      "Use subgroup findings to explain, qualify, or add context to the overall result.\n",
      
      "4. Highlight statistically significant differences only when p < 0.05. Do not describe non-significant ",
      "differences as meaningful or suggest that an association exists when statistical evidence is lacking.\n",
      
      "5. Where an overall comparison across stratifiers is available, report and interpret it before discussing ",
      "specific subgroup comparisons.\n",
      
      "6. For statistically significant comparisons, report the relevant p-value to four decimal places and include ",
      "95% confidence intervals where available. Ensure that confidence intervals are clearly linked to the corresponding estimates.\n",
      
      "7. Use the numbers to explain the magnitude and direction of findings. Where appropriate, describe which ",
      "groups had higher or lower estimates, the extent of the difference, and which findings are most notable.\n",
      
      "8. Go beyond numerical repetition. Translate the statistical results into clear, meaningful messages that help ",
      "the reader understand what the findings indicate. Where the tables support a clear pattern, describe that pattern explicitly.\n",
      
      "9. Distinguish clearly between descriptive differences and statistically significant differences. Do not imply ",
      "causality, explanations, or conclusions that are not supported by the data.\n",
      
      "10. Where several tables or indicators address the same underlying concept, synthesise them into one coherent ",
      "interpretation rather than repeating similar findings. If related indicators are available, focus on the indicator ",
      "that provides the clearest and most informative message unless the additional indicator adds materially different information.\n",
      
      "11. Prioritise findings according to their importance to the reader. Focus on results that show substantial ",
      "differences, important inequalities, notable patterns, or findings that materially contribute to understanding ",
      "the section. Minor or redundant numerical differences should be omitted.\n",
      
      "12. Ensure that the narrative has a logical flow: overall finding → important differences → key subgroup findings ",
      "→ interpretation and implications supported by the data.\n",
      
      "13. Do not simply reproduce table values in sequence. Integrate related findings into sentences and paragraphs ",
      "so that the narrative reads as an analytical interpretation rather than a description of the tables.\n",
      
      "14. Do not start a sentence with a number. Integrate percentages, estimates, counts, confidence intervals, ",
      "and p-values naturally within sentences.\n",
      
      "15. Use precise statistical language. Avoid words such as 'significant' unless the difference meets the ",
      "specified p < 0.05 threshold. Use 'higher', 'lower', 'increased', 'decreased', or 'differed' where appropriate.\n",
      
      "16. Do not overstate findings. Avoid causal language such as 'led to', 'caused', or 'resulted in' unless the ",
      "study design and tables explicitly support a causal interpretation.\n",
      
      "17. Keep the narrative concise but sufficiently detailed to be informative for a formal report. Avoid repetition ",
      "of the same finding, unnecessary methodological explanation, and commentary that does not add interpretation.\n",
      
      "18. End the section with the main takeaway or key message emerging from the results, where appropriate. ",
      "The reader should be able to understand the principal finding without referring back to the tables.\n",
      
      "19. Before finalising, check that all reported numbers, percentages, confidence intervals, and p-values exactly ",
      "match the supplied tables. Do not calculate, infer, or invent values that are not supported by the tables.\n",
      
      "20. Write the final narrative directly in ", language,
      ". Do not provide an introduction, explanation of your approach, bullet-point summary, or commentary about the task. \n",
      "Note - The reported p-values are based on tests of overall differences across variable levels (e.g., chi-square tests for categorical variables and t-tests for comparisons of continuous variables). Interpret these p-values 
       according to the test provided and do not imply that they represent a test of a specific level or subgroup.\n",
      'If p-value = 0.0000 then you need to rewrite it as <0.0001 in the narrative.\n',
      "Do not bold, underline, or otherwise format the text. Produce polished, report-ready prose only.",
      "Do not show 95% CIs that are neither interpretable nor plausible",
      no_meta_text
    )
    
    # Simplified prompt when significance reporting is disabled
    prompt2 = paste0(
      "You are provided with the following tables:\n\n",
      all_tables_text, "\n\n",
      "Write a report-ready narrative summary for this section for ", country,
      " in ", language, ". The narrative should synthesise the findings across all tables, ",
      "identify the most important messages, and explain what the results show rather than simply listing numbers.\n\n",
      
      "Instructions:\n",
      "1. Critically review all tables before writing. Identify the most important findings, patterns, ",
      "differences, and trends, and prioritise these in the narrative. Do not describe every number or table unnecessarily.\n",
      
      "2. Begin with the overall estimate or population-level finding before presenting subgroup or stratified results. ",
      "Use subgroup findings to explain, qualify, or add context to the overall result.\n",
      
      "3. Where an overall comparison across stratifiers is available, report and interpret it before discussing ",
      "specific subgroup comparisons.\n",
      
      "4. Use the numbers to explain the magnitude and direction of findings. Where appropriate, describe which ",
      "groups had higher or lower estimates, the extent of the difference, and which findings are most notable.\n",
      
      "5. Go beyond numerical repetition. Translate the statistical results into clear, meaningful messages that help ",
      "the reader understand what the findings indicate. Where the tables support a clear pattern, describe that pattern explicitly.\n",
      
      "6. Distinguish clearly between descriptive differences. Do not imply ",
      "causality, explanations, or conclusions that are not supported by the data.\n",
      
      "7. Where several tables or indicators address the same underlying concept, synthesise them into one coherent ",
      "interpretation rather than repeating similar findings. If related indicators are available, focus on the indicator ",
      "that provides the clearest and most informative message unless the additional indicator adds materially different information.\n",
      
      "8. Prioritise findings according to their importance to the reader. Focus on results that show substantial ",
      "differences, important inequalities, notable patterns, or findings that materially contribute to understanding ",
      "the section. Minor or redundant numerical differences should be omitted.\n",
      
      "9. Ensure that the narrative has a logical flow: overall finding → important differences → key subgroup findings ",
      "→ interpretation and implications supported by the data.\n",
      
      "10. Do not simply reproduce table values in sequence. Integrate related findings into sentences and paragraphs ",
      "so that the narrative reads as an analytical interpretation rather than a description of the tables.\n",
      
      "11. Do not start a sentence with a number. Integrate percentages, estimates, and counts ",
      " naturally within sentences.\n",
      
      "12. Use precise language. Use 'higher', 'lower', 'increased', 'decreased', or 'differed' where appropriate.\n",
      
      "13. Do not overstate findings. Avoid causal language such as 'led to', 'caused', or 'resulted in' unless the ",
      "study design and tables explicitly support a causal interpretation.\n",
      
      "14. Keep the narrative concise but sufficiently detailed to be informative for a formal report. Avoid repetition ",
      "of the same finding, unnecessary methodological explanation, and commentary that does not add interpretation.\n",
      
      "15. End the section with the main takeaway or key message emerging from the results, where appropriate. ",
      "The reader should be able to understand the principal finding without referring back to the tables.\n",
      
      "16. Before finalising, check that all reported numbers and percentages exactly ",
      "match the supplied tables. Do not calculate, infer, or invent values that are not supported by the tables.\n",
      
      "17. Write the final narrative directly in ", language,
      "Do not provide an introduction, explanation of your approach, bullet-point summary, or commentary about the task. ",
      "Do not bold, underline, or otherwise format the text. Produce polished, report-ready prose only.",
      no_meta_text
    )
    
    ### Select appropriate prompt
    if(report_signf == 'No'){prompt = prompt2} else{ prompt = prompt1}

    ## Figures shown with this subsection (from script 3b): tell the LLM
    ## their numbers so the text can cite them
    sub_figures = report_figures %>% dplyr::filter(section_title == i, sub_section_text == j)

    if (nrow(sub_figures) > 0) {
      figure_text = paste0("Figure ", sub_figures$figure_no, ": ", sub_figures$title,
                           ". It shows ", sub_figures$shows, ". Values: ", sub_figures$key_values,
                           collapse = "\n")
      prompt = paste0(prompt, "\n\n",
        "Figures: the following numbered figures are printed directly after this text.\n",
        figure_text, "\n",
        "Refer to each of these figures by its number where you discuss its indicator, ",
        "for example '(Figure ", sub_figures$figure_no[1], ")' or 'as Figure ", sub_figures$figure_no[1],
        " shows'. Cite every figure listed here at least once, and do not mention any other figure numbers. ",
        "Do not describe colours or the layout of the figures.")
    }
    
    ## A subsection without a chart gets a table of its indicators instead
    ## (built in R from the same numbers; numbered Table 1, 2, ...): tell
    ## the LLM its number so the text can cite it
    sub_table = NULL
    if (nrow(sub_figures) == 0) {
      sub_table = results_table(section_data_tables %>% dplyr::filter(sub_section_text == j))
    }
    if (!is.null(sub_table)) {
      table_no = table_no + 1
      prompt = paste0(prompt, "\n\n",
        "Table: the results of this subsection are printed as Table ", table_no,
        " directly after this text. Refer to it as '(Table ", table_no, ")' or 'as Table ", table_no,
        " shows' at least once, and do not mention any other table numbers.")
    }

    ###
    prompt = enc2utf8(paste(prompt, collapse = "\n"))
    
    ## Call LLM wrapper to generate narrative, unless the subsection's table
    ## has no values (indicators dropped for fewer than min_denominator
    ## respondents, or all missing): then a note for the authors instead
    table_empty = !table_has_values(sub_section_data_tables)
    if (table_empty) {
      complete_narrative = paste0(
        "[No results to report: the table for this subsection has no values (no data, or fewer than ",
        denom_limit, " respondents for its indicators). Check the data or the input matrix, ",
        "or delete this subsection.]")
      message("Section '", i, "', subsection '", j, "': table has no values, LLM not called.")
    } else {
      complete_narrative = llm_wrapper_connect(prompt)
    }
    
    ##
    # Translate subsection header if needed
    if(language!='english')
    {
      tanslated_sub_header = llm_translate(j)
    }else{tanslated_sub_header = j}
    
    # Keep the findings text for the executive summary (written after all
    # sections); notes about empty tables are left out
    if (!table_empty) {
      all_findings_texts = c(all_findings_texts,
                             paste0(translated_section_header, " - ", tanslated_sub_header, ":\n",
                                    complete_narrative))
    }
    note_attention(i, tanslated_sub_header, complete_narrative, always = table_empty)

    #
    sec_doc = sec_doc %>% body_add_par(tanslated_sub_header, style = "heading 3")
    #
    paragraphs = strsplit(complete_narrative, "\\n\\n")[[1]]
    #
    for (paragraph in paragraphs) {

      # Mentions of "Figure N" / "Table N" become live references (Word fields)
      sec_doc = sec_doc %>%
        add_text_paragraph(trimws(paragraph), highlight_all = table_empty,
                           refs = list(figure = report_figures$figure_no, table = seq_len(table_no))) %>%
        body_add_par('\n')
    }

    ## Or its table: "Table N. Title" above it (a Word caption with a live
    ## number)
    if (!is.null(sub_table)) {
      sec_doc = sec_doc %>%
        add_caption("table", table_no, translated_table_label, tanslated_sub_header) %>%
        body_add_flextable(sub_table, align = "center") %>%
        body_add_par("", style = "JustifiedNormal")      # space under the table
    }

    ## Insert this subsection's figures after its text: chart + "Figure N. Title"
    for (f in seq_len(nrow(sub_figures))) {
      fig_title = sub_figures$title[f]
      if (language != 'english') fig_title = llm_translate(fig_title)
      fig_width = 6.27                                  # full text width (inches)
      fig_height = fig_width * sub_figures$height_cm[f] / sub_figures$width_cm[f]

      sec_doc = sec_doc %>%
        body_add_fpar(fpar(external_img(file.path(output_dir, "charts", "emf", sub_figures$emf_file[f]),
                                        width = fig_width, height = fig_height),
                           fp_p = fp_par(text.align = "center", padding.top = 6))) %>%
        # "Figure N. Title" as a Word caption with a live number
        add_caption("figure", sub_figures$figure_no[f], translated_figure_label, fig_title)
      if (nzchar(sub_figures$subtitle[f])) {
        sec_doc = sec_doc %>%
          body_add_fpar(fpar(ftext(sub_figures$subtitle[f], fp_text(italic = TRUE, font.size = 8, color = "#555555")),
                             fp_p = fp_par(text.align = "center", padding.bottom = 12)))
      }
    }
  }
  
  # Save section document
  sec_doc = fix_picture_sizes(sec_doc)
  print(sec_doc,target=file.path(folder_path, paste0(sect_no,'_section_file.docx')))
  
  sect_no=sect_no+1
  
  # Append references
  #all_references = c(all_references, translated_ref)
}

##---------------------------------------------------------
## Executive summary, drafted from the findings text written above
##---------------------------------------------------------
# The LLM gets only the findings text it wrote for the result chapters
# (no tables), so it can only summarise what the report says. Afterwards R
# checks that every number in the summary appears in that text; if not, the
# LLM gets one chance to correct it, and any number still not found is
# flagged in red under the summary for the authors to check.

findings_text = paste(all_findings_texts, collapse = "\n\n")

summary_prompt = paste0(
  "Below is the findings text of a WHO STEPS survey report on noncommunicable disease risk factors in ",
  country, " (", survey_year, "), chapter by chapter.\n\n",
  findings_text, "\n\n",
  "Task: write the executive summary of this report in ", language, ".\n",
  "Instructions:\n",
  "1. It must fit on one A4 page: 300 to 400 words, in 4 to 6 short paragraphs separated by blank lines.\n",
  "2. Open with one sentence on the survey (WHO STEPS survey, ", country, ", ", survey_year, "), then give the ",
  "most important findings across the risk factors and conditions, and end with the main message for policy.\n",
  "3. Use only facts and numbers that appear in the text above, written exactly as they appear there. ",
  "Do not calculate, round, combine or invent any number.\n",
  "4. Do not cite figures, tables or chapters, and do not add references.\n",
  "5. Do not use headings, bullet points, bold or other formatting. Output only the summary text, ",
  "without any introduction or comment.",
  no_meta_text
)
executive_summary = llm_wrapper_connect(enc2utf8(summary_prompt))

# Number check: every number in the summary must be in the findings text
# (or be the survey year)
check_source = paste(findings_text, survey_year)
wrong_numbers = unmatched_numbers(executive_summary, check_source)
if (length(wrong_numbers) > 0) {
  message("Executive summary: numbers not found in the report text (", paste(wrong_numbers, collapse = ", "),
          "); asking the LLM to correct them.")
  executive_summary = llm_wrapper_connect(enc2utf8(paste0(
    summary_prompt, "\n\nA first draft of the summary was:\n\n", executive_summary, "\n\n",
    "These numbers in that draft do not appear in the report text: ", paste(wrong_numbers, collapse = ", "),
    ". Rewrite the summary using only numbers that appear in the report text. Output only the summary.")))
  wrong_numbers = unmatched_numbers(executive_summary, check_source)
}
if (length(wrong_numbers) > 0) {
  warning("Executive summary still quotes numbers not found in the report text: ",
          paste(wrong_numbers, collapse = ", "), ". They are flagged in the report.", call. = FALSE)
}

##---------------------------------------------------------
## Headings of the front matter and opening chapters
##---------------------------------------------------------
# Translated by the LLM when the report language is not English
translate_title = function(x) if (language != 'english') llm_translate(x) else x
translated_toc_header = translate_title("Table of Contents")
translated_summary_header = translate_title("Executive Summary")
translated_front_matter = vapply(front_matter_pages, translate_title, character(1))
translated_intro_chapters = vapply(intro_chapters, translate_title, character(1))
cover_title = if (language != 'english') llm_translate(report_title) else report_title

#####
## Combine everything into one document
#####
combined_report = officer::read_docx('templates/section_template.docx') %>% add_caption_style()

# Cover page (full A4, green, no margins or page number)
combined_report = add_cover_page(combined_report, cover_title, country, survey_year,
                                 png_file = file.path(temp_dir, "cover_page.png"), colour = steps_green)

# Table of contents. The title is not a heading, so it is not listed in
# the table itself. The table is a Word field: Word asks to update it when
# the report is opened (or right-click it > Update Field).
combined_report = combined_report %>%
  body_add_fpar(fpar(ftext(translated_toc_header, fp_text_lite(font.size = 16, color = "#2F5496")),
                     fp_p = fp_par(padding.bottom = 12))) %>%
  body_add_toc(level = toc_levels) %>%
  body_add_break()

# Title-only pages (Foreword, Acknowledgements), not numbered
for (page_title in translated_front_matter) {
  combined_report = add_title_only_page(combined_report, page_title)
}

# Executive summary, not numbered
combined_report = add_unnumbered_heading(combined_report, translated_summary_header)
# Headline figures (chart from script 3b, not numbered) above the text:
# six tiles with the key risk factors, both sexes, men and women
headline_csv = file.path(temp_dir, "headline_figures.csv")
if (file.exists(headline_csv)) {
  headline_info = read.csv(headline_csv, fileEncoding = "UTF-8")
  headline_width = 6.27                                  # full text width (inches)
  combined_report = combined_report %>%
    body_add_fpar(fpar(external_img(file.path(output_dir, "charts", "emf", headline_info$emf_file[1]),
                                    width = headline_width,
                                    height = headline_width * headline_info$height_cm[1] / headline_info$width_cm[1]),
                       fp_p = fp_par(text.align = "center", padding.top = 6, padding.bottom = 12))) %>%
    fix_picture_sizes()
}
for (paragraph in strsplit(executive_summary, "\n\\s*\n")[[1]]) {
  if (nzchar(trimws(paragraph))) {
    combined_report = add_text_paragraph(combined_report, trimws(paragraph),
                                         refs = list(figure = report_figures$figure_no, table = seq_len(table_no)))
  }
}
note_attention(translated_summary_header, "", executive_summary)
# Numbers the check could not find: a note for the authors, in yellow
if (length(wrong_numbers) > 0) {
  combined_report = add_text_paragraph(combined_report, highlight_all = TRUE, paste0(
    "[Check before publishing: these numbers were not found in the report text: ",
    paste(wrong_numbers, collapse = ", "), "]"))
  note_attention(translated_summary_header, "numbers not found in the report text", "", always = TRUE)
}
# Opening chapters, title only, each on a new page. Heading 1 is numbered
# automatically, so these are 1., 2., 3. and the result chapters below
# follow on from them. (The last page before the result chapters ends
# without a page break: each result chapter starts a new page itself.)
for (k in seq_along(translated_intro_chapters)) {
  combined_report = combined_report %>%
    body_add_break() %>%
    body_add_par(translated_intro_chapters[k], style = "heading 1") %>%
    body_add_par("", style = "JustifiedNormal")
}

#####
## Add the result chapters (section files)

all_section_reports = file.path(folder_path, paste0(seq_along(unique(reporting_matrix$section_title)),
                                                   '_section_file.docx'))

all_section_titles = unique(reporting_matrix$section_title)

# Loop through each section file and append it. A section with an
# infographic (script 5) starts with it as a full A4 page.
for(k in seq_along(all_section_reports)) {

  section_infographic = infographic_for_section(all_section_titles[k], infographic_pages)

  if (!is.null(section_infographic)) {
    # The page break comes with the infographic page (section breaks)
    combined_report = add_infographic_page(combined_report, section_infographic)
  } else {
    # Otherwise start the chapter on a new page
    combined_report = combined_report %>% body_add_break(pos = "after")
  }

  # The section file's own footer (page number) would be added on top of the
  # report's footer and show the page number twice: insert a copy without it
  section_copy = officer::read_docx(all_section_reports[k])
  xml2::xml_remove(xml2::xml_find_all(docx_body_xml(section_copy),
                                      "//w:sectPr/w:footerReference | //w:sectPr/w:headerReference",
                                      c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")))
  section_copy_file = file.path(folder_path, paste0(k, "_section_copy.docx"))
  print(section_copy, target = section_copy_file)

  combined_report = combined_report %>%
    officer::body_add_docx(section_copy_file, pos = "after")
}

#### Adding reference list

# (not a numbered chapter)
combined_report = combined_report %>% body_add_break() %>%
  add_unnumbered_heading(translated_ref_list)
#
##---------------------------------------------------------
## Generate reference list from background text
##---------------------------------------------------------

# Ask LLM to extract full reference details in APA format
adj_list_reference = llm_wrapper_connect(
  paste0(
    "Review the following text and identify the publications, reports, surveys, ",
    "or other authoritative sources that are relevant to the information presented. ",
    "Generate a clean reference list for the sources that are relevant to the text.\n\n",
    
    "For each reference, provide the bibliographic information available or identifiable, ",
    "including authors or organisation, year, title, journal or publisher, volume, issue, ",
    "pages, and DOI or URL where applicable.\n\n",
    
    "OUTPUT REQUIREMENTS:\n",
    "- Output ONLY the reference list.\n",
    "- Provide one reference per line.\n",
    "- Use APA-style formatting.\n",
    "- Output references as plain text only.\n",
    "- Do NOT use Markdown formatting.\n",
    "- Do NOT use asterisks (*) or double asterisks (**).\n",
    "- Do NOT use underscores for formatting.\n",
    "- Do NOT use HTML or XML tags.\n",
    "- Do NOT bold, italicise, or underline any text.\n",
    "- Do NOT include headings, bullets, numbering, explanations, or commentary.\n",
    "- Do NOT include statements such as 'I cannot provide', 'insufficient information', ",
    "'please provide more information', or similar messages.\n\n",
    
    "ACCURACY REQUIREMENTS:\n",
    "- Select references that are directly relevant to the claims in the text.\n",
    "- Do not include unrelated references.\n",
    "- Do not invent references or bibliographic details.\n",
    "- Do not invent DOIs or URLs.\n",
    "- If some bibliographic details are unavailable, provide the reference using the ",
    "information that can be reliably identified rather than returning an explanation.\n",
    "- Remove duplicate references.\n
       - Provide url links where feasible.\n",
    
    "TEXT TO REVIEW:\n\n",
    paste0(all_background_texts, collapse = '.')
  )
)

# Split references by line breaks
reference_list = unlist(strsplit(adj_list_reference, "\n\n"))
reference_list = unlist(strsplit(reference_list, "\n"))

# Remove extra whitespace
reference_list = trimws(reference_list)
#
if(language!='english')
{
  # Translate references
  refs = paste(capture.output(write.csv(reference_list, row.names=FALSE)), collapse="\n")
  translated_ref = llm_translate(refs)
  translated_ref = unlist(strsplit(reference_list, "\n"))[-1]
  
}else{
  
  # Use original English text
  translated_ref = reference_list
}

#
item = NULL

# Add references as bullet points
for (item in translated_ref) {
  combined_report = combined_report %>% add_text_paragraph(item, style = "bullet")
}
note_attention(translated_ref_list, "", translated_ref)

#######
# Turn the infographic markers into real A4 page sections
combined_report = finish_infographic_pages(combined_report)

# Save final combined narrative report
report_file = paste0(output_dir, '/', country_ISO, '-', survey_year, '_Combined_Narrative_Report_', format(Sys.time(), "%d-%b-%y_%H-%M-%S"), '.docx')
print(combined_report, target = report_file)
# Word updates all fields when the report is opened: table of contents,
# and figure and table numbers with every mention of them
set_update_fields_on_open(report_file)

# List the places highlighted in yellow, which need the authors' attention
if (nrow(attention_items) > 0) {
  attention_items = unique(attention_items)
  message("\nThe report has text highlighted in yellow that needs your attention (",
          nrow(attention_items), " places) in ", basename(report_file), ":\n",
          paste0("  - ", attention_items$chapter,
                 ifelse(nzchar(attention_items$part), paste0(" > ", attention_items$part), ""),
                 collapse = "\n"))
} else {
  message("\nReport saved: ", basename(report_file), " (nothing highlighted for attention).")
}
