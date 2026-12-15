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
#all_references = NULL
all_background_texts = NULL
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
           Insert academic style references within the text, but do not list them."))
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
  sec_doc = officer::read_docx('templates/section_template.docx') %>%
    body_add_par(translated_section_header,   style = "heading 1", pos = 'on') %>%
    body_add_par(translated_background_header, style = "heading 2") %>%
    body_add_par(translated_background_text,   style = "JustifiedNormal") %>%
    body_add_par(translated_measures_header,   style = "heading 2")%>%
    body_add_par(intro_text, style = "JustifiedNormal")
  
  # Add survey measures bullet points
  for (item in bullet_items) {
    sec_doc = sec_doc %>% body_add_par(item, style = "bullet")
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
      "Do not show 95% CIs that are neither interpretable nor plausible"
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
      "Do not bold, underline, or otherwise format the text. Produce polished, report-ready prose only."
      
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
    
    ###
    prompt = enc2utf8(paste(prompt, collapse = "\n"))
    
    ## Call LLM wrapper to generate narrative
    complete_narrative = llm_wrapper_connect(prompt)
    
    ##
    # Translate subsection header if needed
    if(language!='english')
    {
      tanslated_sub_header = llm_translate(j)
    }else{tanslated_sub_header = j}
    
    #
    sec_doc = sec_doc %>% body_add_par(tanslated_sub_header, style = "heading 3")
    #
    paragraphs = strsplit(complete_narrative, "\\n\\n")[[1]]
    #
    for (paragraph in paragraphs) {

      sec_doc = sec_doc %>%
        body_add_par(
          value = trimws(paragraph),
          style = "JustifiedNormal"
        ) %>% body_add_par('\n')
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
        body_add_fpar(fpar(ftext(paste0(translated_figure_label, " ", sub_figures$figure_no[f], ". "),
                                 fp_text(bold = TRUE, font.size = 10)),
                           ftext(fig_title, fp_text(font.size = 10)),
                           fp_p = fp_par(text.align = "center", padding.bottom = 12)))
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

#####
## Combine all section reports into one document

all_section_reports = file.path(folder_path, paste0(seq_along(unique(reporting_matrix$section_title)),
                                                   '_section_file.docx'))

###
combined_report = officer::read_docx('templates/section_template.docx')
all_section_titles = unique(reporting_matrix$section_title)

# Loop through each section file and append it. A section with an
# infographic (script 5) starts with it as a full A4 page.
for(k in seq_along(all_section_reports)) {

  section_infographic = infographic_for_section(all_section_titles[k], infographic_pages)

  if (!is.null(section_infographic)) {
    # The page break comes with the infographic page (section breaks)
    combined_report = add_infographic_page(combined_report, section_infographic,
                                           first_in_document = (k == 1))
  } else if (k > 1) {
    # Add page break between sections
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

combined_report = combined_report %>%  
  body_add_par(translated_ref_list,   style = "heading 1")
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
  combined_report = combined_report %>% body_add_par(item, style = "bullet")
}

#######
# Turn the infographic markers into real A4 page sections
combined_report = finish_infographic_pages(combined_report)

# Save final combined narrative report
print(combined_report, target = paste0(output_dir, '/', country_ISO, '-', survey_year, '_Combined_Narrative_Report_', format(Sys.time(), "%d-%b-%y_%H-%M-%S"), '.docx'))
