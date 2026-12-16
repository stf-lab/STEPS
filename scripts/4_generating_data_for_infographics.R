############################################################
## SCRIPT FOR GENERATING ANALYSIS FOR INFOGRAPHICS 
############################################################

# -----------------------------------------------------------
# Define paths for Excel template and output workbook
# -----------------------------------------------------------

# Path to the original Excel template containing chart structures
file = 'templates/template_data_fromR.xlsx'

# Path where the updated Excel file will be saved: the survey's temp folder
# (only the infographic workbook reads it; the tracked template folder is
# never changed)
save_file = file.path(temp_dir, 'data_infographics.xlsx')
unlink(file.path(output_dir, 'data_fromR.xlsx'))   # old name and place

# -----------------------------------------------------------
# Load the existing Excel workbook and required sheets
# -----------------------------------------------------------

# Load the workbook while preserving formulas and formatting
wb = loadWorkbook(file)

# Read the sheet containing infographic data structure
# skipEmptyRows = FALSE ensures row alignment is preserved
existing = read.xlsx(file, 'data', skipEmptyRows = FALSE)

# Read language translations for infographic labels
# Only extract the column corresponding to the selected language
transl_lang = read.xlsx(file, 'languages', skipEmptyRows = FALSE)[,language]

## ----------------------------------------------------------
## Identify indicators used in the infographic template
## ----------------------------------------------------------

# Extract all unique indicator variables used in the template
infographic_vars = na.omit(unique(existing$ind_level))

# -----------------------------------------------------------
# Filter indicator matrix to keep only relevant infographic indicators
# -----------------------------------------------------------

infographic_matrix = indicator_matrix %>% rowwise() %>%
  mutate(
    # Search function identifies indicator groups matching infographic variables
    ind_info = infog_search_vars(ind_group = indicator_var, ind_var = infographic_vars)) %>%
               dplyr::filter(ind_info == TRUE)

### ----------------------------------------------------------
### Define stratifiers used in infographic calculations
### ----------------------------------------------------------

# Combine column and row stratifiers with additional demographic stratifiers
all_stratifiers = c(col_strat_variable,row_strat_variables,'sex_age','bin_age')

# -----------------------------------------------------------
# Compute indicator values for infographic indicators
# -----------------------------------------------------------

# Generate indicator values by applying gen_numbers_fn across sections

indicator_results <- do.call(
  rbind,
  lapply(unique(infographic_matrix$section), gen_numbers_fn)) %>%
  mutate(col2 = as.numeric(col2))
         
# indicator_results = do.call('rbind',
#                             future_lapply(unique(infographic_matrix$section),
#                                           gen_numbers_fn))%>%
#                     mutate(col2 = as.numeric(col2))

##
# Rename columns for clarity and compatibility with template keys
colnames(indicator_results)=c("ind_level","var_strat_level","value")

##################### Exporting the numbers to Excel template with charts ###########################

# -----------------------------------------------------------
# Update Excel template values based on matching indicator keys
# -----------------------------------------------------------

# Match computed results with existing template rows
updated = existing %>% 
  left_join(
    indicator_results %>% 
      distinct(ind_level, var_strat_level, .keep_all = TRUE),
    by = c("ind_level", "var_strat_level"), suffix = c("", "_new")) %>% 
  
  # left_join(indicator_results, by = c("ind_level", "var_strat_level"), 
  #           suffix = c("", "_new")) %>%
  
  # Replace existing values with newly computed values when available
  mutate(value = ifelse(!is.na(value_new), value_new, value)) %>% 
  
  # Remove temporary column
  dplyr::select(-c(value_new))

# Extract updated values column
new_values = updated$value

# -----------------------------------------------------------
# Write updated values into the Excel template
# -----------------------------------------------------------

# Write updated numeric values into column 4 (value column)
# startRow = 2 preserves header row
writeData(wb, sheet = "data", x = new_values, 
          startCol = 4, startRow = 2, colNames = FALSE, rowNames = FALSE)

# -----------------------------------------------------------
# Write translated indicator labels into the Excel template
# -----------------------------------------------------------

# Insert translated labels into column 3
writeData(wb, sheet = "data", x = transl_lang, 
          startCol = 3, startRow = 2, colNames = FALSE, rowNames = FALSE)

# -----------------------------------------------------------
# Save updated workbook without modifying existing formulas
# -----------------------------------------------------------

saveWorkbook(wb, save_file, overwrite = TRUE)

file.copy(
  from = "templates/infographic charts.xlsx",
  to   = paste0(output_dir, '/', country_ISO, '-', survey_year, '-infographic charts.xlsx'),
  overwrite = TRUE
)




# -----------------------------------------------------------
# Infographic pages for the report (exact A4)
# -----------------------------------------------------------
# Excel opens the infographic workbook just saved in the outputs folder,
# refreshes it from temp/data_infographics.xlsx, and prints each risk-factor sheet to
# one A4 page (PDF, no margins), and copies it as a vector picture (EMF)
# that script 5 puts in the report as a full page at the start of the
# matching section. All pages together: outputs/<ISO>-<year>_infographics_<date>_<time>.pdf.
# Single pages (in temp): temp/emf/NN_<sheet>.emf and
# temp/infographics_pdf/NN_<sheet>.pdf. If Excel cannot make the EMF, the
# report uses a picture (PNG) of the PDF page instead.
#
# Needs Windows with Microsoft Excel. Without Excel this part is skipped
# and the report is made without infographic pages.
#
# To change an infographic's design, edit templates/infographic charts.xlsx
# in Excel; the next run uses it.

# Which sheet goes with which report section: the pattern is searched (not
# case sensitive) in the section titles of the input matrix
infographic_sections = data.frame(
  sheet = c("Tobacco", "Alcohol Use", "Diet", "Physical Activity", "Raised blood pressure",
            "BMI", "Diabetes", "Raised cholesterol", "Cardiovascular disease",
            "Lifestyle advice", "Multiple risk factors"),
  section_pattern = c("tobacco", "alcohol", "diet", "physical", "blood pressure|hypertension",
                      "overweight|obesity|body mass", "diabetes|blood glucose", "cholesterol",
                      "cardiovascular", "advice", "multiple risk"),
  stringsAsFactors = FALSE
)

# Pages from earlier versions of the scripts (outputs/infographics/ folder)
unlink(file.path(output_dir, "infographics"), recursive = TRUE)

infographic_pages = export_infographic_pages(
  workbook     = paste0(output_dir, '/', country_ISO, '-', survey_year, '-infographic charts.xlsx'),
  data_file    = save_file,
  sheets       = infographic_sections,
  output_dir   = file.path(temp_dir, "emf"),
  pdf_dir      = file.path(temp_dir, "infographics_pdf"),
  combined_pdf = file.path(output_dir, paste0(country_ISO, '-', survey_year, '_infographics_',
                                              format(Sys.time(), "%d-%b-%y_%H-%M-%S"), '.pdf'))
)
