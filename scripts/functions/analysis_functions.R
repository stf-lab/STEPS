################### ------------------------------- ###################
# FUNCTIONS: DATA PROCESSING
################### ------------------------------- ###################

# Function to search whether a set of variables appears inside a logical expression.
# This is useful when checking whether a user-defined denominator condition
# references particular variables before evaluating the condition.
search_vars = function(nonexist_vars = 'selected', logic_denom) {
  
  # Create a regex pattern by collapsing variable names with OR operator
  pattern = paste(tolower(nonexist_vars), collapse="|")
  
  # Search for pattern within the logical expression string
  found = grepl(pattern, logic_denom)
  
  # Return TRUE if any variable is detected, otherwise FALSE
  return(found)
}

# Helper function used to clean semicolon-separated fields.
# Some datasets store multiple responses in one column separated by ';'.
# This function removes a specified element by index and reconstructs the string.
clean_field = function(field, remove_idx) {
  
  # Split string into individual components
  parts = strsplit(as.character(field), ";")[[1]]
  
  # Remove the specified index unless sentinel value (999) is supplied
  if (!identical(remove_idx, 999)) parts = parts[-remove_idx]
  
  # If nothing remains return NA, otherwise recombine values
  if (length(parts) == 0) NA_character_ else paste(parts, collapse = ";")
}

################### ------------------------------- ###################
# FUNCTIONS FOR GENERATING THE DATABOOK
################### ------------------------------- ###################

#######################################################################
# NUMERIC DEMOGRAPHIC SUMMARY TABLE
#######################################################################

# Function generating a demographic summary for numeric variables.
# Results are stratified by a specified variable (default: agerange)
# and presented separately for men, women, and totals.

demog_numeric = function(strat_variable = 'agerange')
{
  s_position = grep(strat_variable, row_strat_variables)[1]
  # Create a summary table by grouping data based on the specified stratification variable and sex
  summary_table = datum %>%
    # Group by the stratification variable and sex, and calculate counts and means
    group_by(eval(parse(text=strat_variable)), sex,.drop = FALSE) %>%
    summarise(count = n(), # Count of observations
              mean_var = round(mean(eval(parse(text = k)), na.rm = TRUE),1)) %>%# Mean of the variable (rounded to 1 decimal place)
    pivot_wider(names_from = sex, values_from = c(count, mean_var)) %>%    # Reshape data to wide format, with separate columns for counts and means by sex
    # Handle missing values and calculate total counts
    mutate(
      across(contains(c("Men", "Women")), ~coalesce(., 0)),# Replace NA values with 0 for counts
      Total_Count = rowSums(across(contains(c("count_Men", "count_Women")), as.numeric), na.rm = TRUE) # Total count of observations
    ) %>%
    ungroup() %>%
    left_join(# Join with data aggregated by stratification variable to get total mean values
      datum %>%
        group_by(eval(parse(text=strat_variable))) %>%
        summarise(Total_mean = round(mean(eval(parse(text = k)), na.rm = TRUE),1))
    ) %>% full_join(    # Join with overall data aggregated by sex to get overall totals
      datum %>%
        group_by(sex) %>%
        summarise(count = n(), # Overall count of observations by sex
                  mean_var = round(mean(eval(parse(text = k)), na.rm = TRUE),1)) %>% # Overall mean by sex
        pivot_wider(names_from = sex, values_from = c(count, mean_var)) %>%
        mutate(eval(parse(text = paste0(strat_variable, ' = "','Total','"')))) %>% # Add a row for total counts
        add_column(datum %>% summarise(Total_Count = n(),  # Overall total count
                                       Total_mean=round(mean(eval(parse(text = k)), na.rm=T),1))))# Overall mean

  # Define the columns to select for the final summary table
  names_to_select = c("eval(parse(text = strat_variable))",
                      'count_Men','mean_var_Men','count_Women',
                      'mean_var_Women','Total_Count', 'Total_mean')
  # Select the columns from the summary table
  summary_table = summary_table %>% dplyr::select(all_of(names_to_select))
  ###Editing summary_table
  summary_table = summary_table %>% dplyr::mutate(
    # Format means with one decimal place
    mean_var_Men = formatC(round(mean_var_Men,1),format = "f", digits = 1),
    mean_var_Women = formatC(round(mean_var_Women,1),format = "f", digits = 1),
    Total_mean = formatC(round(Total_mean,1),format = "f", digits = 1),
    # Replace values with '-' if counts are below the denominator limit
    mean_var_Men = replace(mean_var_Men,count_Men<denom_limit,'-'),
    mean_var_Women = replace(mean_var_Women,count_Women<denom_limit,'-'),
    Total_mean = replace(Total_mean,Total_Count<denom_limit,'-')
  )
  ###
  
  # Adjust summary table if the stratification variable is not the first
  if(s_position != 1)
  {
    #strat_position = grep(strat_variable,row_strat_variables)
    # Exclude rows with NA in the stratification variable column
    summary_table = summary_table %>% 
                    dplyr::filter(!is.na(`eval(parse(text = strat_variable))`)) ###Excluding the totals row
    # Add a title row for the stratification variable
    summary_table = rbind(c(row_strat_variable_titles[s_position], 
                            rep('',ncol(summary_table)-1)),summary_table %>% 
                            as.matrix())%>%as.data.frame()
  } else{}

  return(summary_table)
}

#######################################################################
# CATEGORICAL DEMOGRAPHIC SUMMARY TABLE
#######################################################################

# Function generating summary tables for categorical variables.
# Counts and percentages are calculated by sex and stratification group.
demog_cat = function (strat_variable = 'agerange')
{
  s_position = grep(strat_variable, row_strat_variables)[1]
  # Create a count table by filtering and grouping data
  if(strat_variable != '')
  {
  count_table = datum %>% dplyr::filter(!is.na(eval(parse(text = k))) & !is.na(eval(parse(text = strat_variable))))
  }else{
    count_table = datum %>% dplyr::filter(!is.na(eval(parse(text = k))))
  }
  
  
  count_table = count_table %>%# Filter out rows with NA values in the specified variable and 'agerange'
    group_by(eval(parse(text=strat_variable)), eval(parse(text=k)), sex, .drop = FALSE) %>%# Group data by stratification variable, the categorical variable (k), and sex
    summarise(n = n()) %>%# Summarize data to get counts
    rename(variable = `eval(parse(text = k))`) %>%# Rename the column for the categorical variable to 'variable'
    # Reshape data to a wide format with separate columns for counts by sex and variable
    pivot_wider(names_from = c(sex, variable), values_from = n) %>%
    mutate(across(contains(c("Men", "Women")), ~coalesce(., 0)))# Replace missing values with 0 for counts
  # Determine unique levels for the categorical variable
  if(sub_matrix$has_log_exp==TRUE)
  {
    unique_levels = c(0,1)# If log_exp is true, use specific levels
  } else{unique_levels = sort(unique(data[,k]))}# Otherwise, use unique levels from the data


  # Ensure that all combinations of sex and unique levels are present in the count_table
  eval(parse(text=paste0('count_table$Men_',unique_levels,'[is.null(count_table$Men_',unique_levels,')]=0', sep='\n')))
  eval(parse(text=paste0('count_table$Women_',unique_levels,'[is.null(count_table$Women_',unique_levels,')]=0', sep='\n')))
  # Calculate total counts for each unique level
  eval(parse(text=paste0('count_table$sex_Total_',
                         unique_levels,'= count_table$Men_',
                         unique_levels,'+ count_table$Women_',unique_levels)))

  # Further mutate the count_table to add total counts and percentages
  count_table = count_table %>%
    mutate(
      # Total counts across all categories
      Total_Count = rowSums(across(contains(c("Men", "Women")), as.numeric), na.rm = TRUE),
      # Percentages for men and women by category
      men_Total_Count = rowSums(across(contains(c("Men"),ignore.case = F), as.numeric), na.rm = TRUE),
      women_Total_Count = rowSums(across(contains(c("Women"),ignore.case = F), as.numeric), na.rm = TRUE),
      #Percentages
      across(contains(c("Men"), ignore.case = F), list(Percentage = ~scales::percent(. / men_Total_Count,accuracy = 0.1, suffix = ''))),
      across(contains(c("Women"), ignore.case = F), list(Percentage = ~scales::percent(. / women_Total_Count,accuracy = 0.1, suffix = ''))),
      # Overall percentage
      across(contains(c("sex"), ignore.case = F), list(Percentage = ~scales::percent(. / Total_Count,accuracy = 0.1, suffix = ''))))

  # Exclude columns related to specific levels if log_exp is true
  if(sub_matrix$has_log_exp==TRUE)
  {
    names_to_excl = grep('_0', names(count_table), v=T)# Identify columns to exclude
    count_table = count_table %>% dplyr::select(-all_of(names_to_excl)) # Drop identified columns
  } else{}

  ###########
  # Adjust the count_table if the stratification variable is not 'agerange' or empty
  #strat_position = grep(strat_variable,row_strat_variables)
  
  if(s_position != 1)
  {
    # Filter out rows with NA values in the stratification variable column
    count_table = count_table %>% 
                  dplyr::filter(!is.na(`eval(parse(text = strat_variable))`)) ###Excluding the any row with NAs
    # Add a title row for the stratification variable and convert to a data frame
    count_table = rbind(c(row_strat_variable_titles[s_position], 
                          rep('',ncol(count_table)-1)),count_table %>% 
                          as.matrix())%>%as.data.frame()
  } else{count_table = count_table %>% as.matrix()%>%as.data.frame()}    # If the stratification variable is 'agerange' or empty, just convert the table to a data frame


  return(count_table)
}

#########################################
# Function: analysis_numeric_fn
# Purpose: Analyze numeric (non-demographic) survey variables with row and column stratification
# Inputs:
#   row_strat - variable for row stratification (default 'agerange')
#   col_strat - variable for column stratification (default 'sex')
# Assumptions:
#   - `data` and `svy_data` are defined in the global environment
#   - `k` is the current variable being analyzed
#   - `denom_condition`, `wt_step`, `median_compute`, `combine_ind`, `row_strat_variables`, and `sub_matrix` are defined

analysis_numeric_fn = function(row_strat = 'agerange', col_strat = 'sex')
{
  #s_position = grep(row_strat, row_strat_variables)
  
  # Filtering and processing data based on condition
if (denom_condition == 'all') {
  # If denominator condition is 'all', include all data with non-NA values
  datum = data %>% 
          dplyr::filter(!is.na(eval(parse(text = k))) & !is.na(eval(parse(text=row_strat))))
  datum[,k] = as.numeric(datum[,k])

  svy_datum = subset(svy_data, !is.na(eval(parse(text = k))) & !is.na(eval(parse(text=row_strat))))
  eval(parse(text = paste0('svy_datum$variables$',k,' = as.numeric(as.character(svy_datum$variables$',k,'))')))
  svy_datum = subset(svy_datum, !is.na(eval(parse(text = k))) & get(wt_step)!=0)
  # If no rows in the data, set survey data to have zero counts for the variable
  if(nrow(datum)==0)
  {
    datum = analysis_data %>%
      dplyr::filter(!!rlang::parse_expr(denom_condition))
    svy_datum = svy_data
    svy_datum$variables[,k]=0
  }

} else {    # Apply a specific condition to filter the data
  datum = data %>% 
          dplyr::filter(!is.na(eval(parse(text = k))) & 
                          !is.na(eval(parse(text=row_strat))) & 
                          eval(parse(text = paste0('(',denom_condition,')'))))
  datum[,k] = as.numeric(datum[,k])
  svy_datum = subset(svy_data, !is.na(eval(parse(text = k))) & 
                       !is.na(eval(parse(text=row_strat))) & 
                       eval(parse(text = paste0('(',denom_condition,')'))))
  ##
  eval(parse(text = paste0('svy_datum$variables$',k,' = as.numeric(as.character(svy_datum$variables$',k,'))')))
  svy_datum = subset(svy_datum, !is.na(eval(parse(text = k))) & get(wt_step)!=0)
  # If no rows in the data, set survey data to have zero counts for the variable
  if(nrow(datum)==0)
  {
    datum = analysis_data %>%
      dplyr::filter(!!rlang::parse_expr(denom_condition))
    svy_datum = svy_data
    svy_datum$variables[,k]=0
  }
}

# Determine degrees of freedom for survey analysis
degrees_freedom = ifelse(degf(svy_datum)==0,1,degf(svy_datum)-1)
# Get levels of the column stratification variable
col_strat_var_levels = names(table(data[,col_strat]))

# Calculate unweighted participant numbers
n_participants = datum %>%
  group_by(eval(parse(text=col_strat)),eval(parse(text=row_strat)), .drop = FALSE) %>%
  reframe(participants=n())%>%
  pivot_wider(names_from = `eval(parse(text = col_strat))`, values_from = participants) %>%
  mutate(`eval(parse(text = row_strat))` = as.character(`eval(parse(text = row_strat))`),
         across(contains(col_strat_var_levels), ~coalesce(., 0)),
         Total=eval(parse(text = paste0("`",col_strat_var_levels,'`' , collapse = '+'))))%>%
  full_join(
    datum %>%
      group_by(eval(parse(text=col_strat)), .drop = FALSE) %>% 
      reframe(participants=n())%>%
      pivot_wider(names_from = `eval(parse(text = col_strat))`, values_from = participants) %>%
      mutate(`eval(parse(text = row_strat))`='Total',across(contains(col_strat_var_levels), ~coalesce(., 0)),
             Total=eval(parse(text = paste0("`",col_strat_var_levels,"`", collapse = '+')))))%>%
  dplyr::filter(!is.na(`eval(parse(text = row_strat))`))
# Rename columns for clarity
colnames(n_participants) = c(paste0('0',row_strat),paste0(colnames(n_participants)[-1],'_a'))
#Calculate weighted participant percentages
est_ciprop = svyby(formula, by = ~eval(parse(text=col_strat))+ eval(parse(text=row_strat)), 
                   design = svy_datum, FUN = svymean, method = "lo", 
                   df = degrees_freedom, vartype = 'ci', na.rm = T)%>%
            full_join(svyby(formula, by = ~eval(parse(text=row_strat)), 
                            design = svy_datum, FUN = svymean, method = "lo", 
                            df = degrees_freedom, vartype = 'ci', na.rm = T) %>%
                        mutate(`eval(parse(text = col_strat))` = 'Total'))%>%
  mutate(ci_l = ifelse(ci_l<0,0,ci_l))
##Totals
# Calculate total weighted percentages
colstrat_var_est_ciprop = svyby(formula, by = ~eval(parse(text=col_strat)), 
                                design = svy_datum, FUN = svymean, method = "lo", 
                                df = degrees_freedom, vartype = 'ci', na.rm = T)%>%
                       mutate(ci_l = ifelse(ci_l<0,0,ci_l))
total_est_ciprop = svymean(formula, design = svy_datum, method = "lo", 
                           df = degrees_freedom, na.rm = T)
conf_interval = confint(total_est_ciprop, df = degrees_freedom, na.rm=T)
conf_interval[conf_interval<0] = 0

total_est_ciprop = cbind(as.vector(total_est_ciprop),ci_l = as.numeric(conf_interval[1]),ci_u=as.numeric(conf_interval[2]))%>%
                   as.data.frame() %>% 
  add_column(`eval(parse(text = col_strat))` = 'Total')
# Rename column for consistency
colnames(total_est_ciprop)[1] = colnames(colstrat_var_est_ciprop)[2]
# Combine estimates and confidence intervals
combined_est_ciprop = est_ciprop %>% 
  mutate(`eval(parse(text = row_strat))` = as.character(`eval(parse(text = row_strat))`)) %>%
                        full_join(colstrat_var_est_ciprop %>% 
                                    mutate(`eval(parse(text = row_strat))`='Total')) %>%
                        full_join(total_est_ciprop %>% 
                                    mutate(`eval(parse(text = row_strat))`='Total'))

#  # Population level estimates if specified
if(any(sub_matrix$pop_level_num_denom!=''& !is.na(sub_matrix$pop_level_num_denom)))
{
  est_ciprop = datum %>%
    group_by(eval(parse(text=col_strat)),eval(parse(text=row_strat)))%>%
               reframe(ind_avg = eval(parse(text = sub_pop_num_denom)), ci_l = NA, ci_u = NA)%>%
               full_join(datum %>%
                           group_by(eval(parse(text=row_strat)))%>%
                           reframe(ind_avg = eval(parse(text = sub_pop_num_denom)), ci_l = NA, ci_u = NA)%>%
                           mutate(`eval(parse(text = col_strat))` = 'Total'))
  #####
  colstrat_var_est_ciprop = datum %>%
    group_by(eval(parse(text=col_strat)))%>%
                            reframe(ind_avg = eval(parse(text = sub_pop_num_denom)), 
                                    ci_l = NA, ci_u = NA)

  ####
  total_est_ciprop = datum %>%
                     reframe(ind_avg = eval(parse(text = sub_pop_num_denom)), 
                             ci_l = NA, ci_u = NA)%>%
                     add_column(`eval(parse(text = col_strat))` = 'Total')
  ###
  combined_est_ciprop = est_ciprop %>% 
    mutate(`eval(parse(text = row_strat))` = as.character(`eval(parse(text = row_strat))`)) %>%
                        full_join(colstrat_var_est_ciprop %>% 
                                    mutate(`eval(parse(text = row_strat))`='Total')) %>%
                        full_join(total_est_ciprop %>% 
                                    mutate(`eval(parse(text = row_strat))`='Total'))%>%
                        mutate(ind_avg=ind_avg*100)%>% as.data.frame()
}

# Compute median and interquartile range (IQR) if specified
if(median_compute==TRUE)
{
  est_ciprop = svyby(formula, by = ~eval(parse(text=col_strat))+ eval(parse(text=row_strat)), 
                     design = svy_datum, FUN = svyquantile, 
                     quantiles = c(.5,.25,.75), method = "lo", 
                     df = degrees_freedom, na.rm.all = T)[,-c(6:8)]%>%
    full_join(svyby(formula, by = ~eval(parse(text=row_strat)), 
                    design = svy_datum, FUN = svyquantile, 
                    quantiles = c(.5,.25,.75), method = "lo", 
                    df = degrees_freedom, na.rm.all = T)[,-c(5:7)]%>%
                mutate(`eval(parse(text = col_strat))` = 'Total'))
  ##Totals
  colstrat_var_est_ciprop = svyby(formula, by = ~eval(parse(text=col_strat)), 
                                  design = svy_datum, FUN = svyquantile, 
                                  quantiles = c(.5,.25,.75), method = "lo", 
                                  df = degrees_freedom, na.rm.all = T)[,-c(5:7)]
  total_est_ciprop = svyquantile(formula, design = svy_datum, method = "lo", 
                                 quantiles = c(.5,.25,.75), 
                                 df = degrees_freedom, ci=FALSE)
  total_est_ciprop = do.call('c',total_est_ciprop)
  #
  total_est_ciprop = cbind(total_est_ciprop[1],total_est_ciprop[2],total_est_ciprop[3])%>%
    as.data.frame() %>% add_column(`eval(parse(text = col_strat))` = 'Total')
  colnames(total_est_ciprop)[1:3] = colnames(colstrat_var_est_ciprop)[2:4]
  ##Combined est_ciprop
  combined_est_ciprop = est_ciprop %>% 
    mutate(`eval(parse(text = row_strat))` = as.character(`eval(parse(text = row_strat))`)) %>%
    full_join(colstrat_var_est_ciprop %>% 
                mutate(`eval(parse(text = row_strat))`='Total')) %>%
    full_join(total_est_ciprop %>% 
                mutate(`eval(parse(text = row_strat))`='Total'))

}
#####
combined_est_ciprop[,3:5] = round(combined_est_ciprop[,3:5],1)
eval(parse(text = paste0('combined_est_ciprop[,',3:5,'] = paste0(formatC(combined_est_ciprop[,',3:5,'],format = "f", digits = 1))')))
##Point estimate
point_estimate = combined_est_ciprop[,1:3]
colnames(point_estimate)=c(col_strat,row_strat,'point_est')
ci_estimate = cbind(combined_est_ciprop[,1:2], 
                    paste0(combined_est_ciprop[,4],' - ',
                           combined_est_ciprop[,5]))
colnames(ci_estimate)=c(col_strat,row_strat,'interval')
##conversion to wider format
point_estimate=point_estimate%>%
  pivot_wider(names_from = all_of(col_strat), values_from = point_est)
colnames(point_estimate) = c(paste0('0',row_strat),paste0(colnames(point_estimate)[-1],'_b'))
#
ci_estimate=ci_estimate%>%
  pivot_wider(names_from = all_of(col_strat), values_from = interval)
colnames(ci_estimate) = c(paste0('0',row_strat),paste0(colnames(ci_estimate)[-1],'_ci'))

# Further formatting and combining results
computed_results = n_participants %>% mutate_all(as.character) %>%
                   left_join(point_estimate %>% 
                               mutate_all(as.character)) %>%
                   left_join(ci_estimate %>% 
                               mutate_all(as.character))
summary_table = computed_results %>% 
  dplyr::select(sort(colnames(computed_results)))
# Handle any missing columns
names_diff = setdiff(c(paste0(col_strat_var_levels,'_',c('a')),
                       paste0(col_strat_var_levels,'_',c('b')),
                       paste0(col_strat_var_levels,'_',c('ci')),
                       'Total_a','Total_b','Total_ci'), 
                     names(summary_table))
if(length(names_diff)>0)
{
  eval(parse(text=paste0('summary_table$`',names_diff,'`=NA')))
}
# Adjust summary table based on row stratification
s_position = grep(row_strat, row_strat_variables)

if(!combine_ind)
{
  if(s_position==1)
  {
  summary_table = summary_table%>%
    dplyr::select(all_of(c(paste0('0',row_strat),
                           sort(c(paste0(col_strat_var_levels,'_',c('a')),
                                  paste0(col_strat_var_levels,'_',c('b')),
                                  paste0(col_strat_var_levels,'_',c('ci')))),'Total_a','Total_b','Total_ci')))
  } else{
  summary_table = summary_table[-nrow(summary_table),]%>%
    dplyr::select(all_of(c(paste0('0',row_strat),
                           sort(c(paste0(col_strat_var_levels,'_',c('a')),
                                  paste0(col_strat_var_levels,'_',c('b')),
                                  paste0(col_strat_var_levels,'_',c('ci')))),'Total_a','Total_b','Total_ci')))
  }
} else{
  if(s_position==1)
  {
    summary_table = summary_table
  } else {
    summary_table = summary_table[-nrow(summary_table),]
    }

}
####Further editing of summary tables
summary_table[summary_table=='NA - NA'] = '-'

return(summary_table)
# }else{}
}

#########################################
# Function: analysis_categorical_fn
# Purpose: Analyze categorical (non-demographic) survey variables with row and column stratification
# Inputs:
#   row_strat - variable for row stratification (default 'agerange')
#   col_strat - variable for column stratification (default 'sex')
# Assumptions:
#   - `data` and `svy_data` exist in the global environment
#   - `k` is the key categorical variable to analyze
#   - `denom_condition`, `wt_step`, `combine_ind`, and `row_strat_variables` are defined globally

analysis_categorical_fn = function(row_strat = 'agerange', col_strat = 'sex')
{
  s_position = grep(row_strat, row_strat_variables)
  # Convert the row stratification variable to a factor, ensuring consistent levels and labels
  data[,row_strat] = factor(data[,row_strat], 
                            levels = names(table(data[,row_strat])), 
                            labels = names(table(data[,row_strat])))
  # Conditional filtering based on the specified denominator condition
  if (denom_condition == 'all') {
    # Filter data where the key variable (k) and the row stratification variable are not missing
    datum = data %>% dplyr::filter(!is.na(eval(parse(text = k))) & 
                                     !is.na(eval(parse(text=row_strat))))
    # Subset the survey design data similarly
    svy_datum = subset(svy_data, !is.na(eval(parse(text = k))) & 
                         !is.na(eval(parse(text=row_strat)))& get(wt_step)!=0)
    # Handle cases where no rows match the filter criteria
    if(nrow(datum)==0)
    {
      datum = analysis_data %>%
        dplyr::filter(!!rlang::parse_expr(denom_condition))
      svy_datum = svy_data
      svy_datum$variables[,k]=0# Set the key variable to 0 if no data matches
    }

  } else {
    # Apply custom filtering condition along with the default criteria
    datum = data %>% dplyr::filter(!is.na(eval(parse(text = k))) & 
                                     !is.na(eval(parse(text=row_strat))) & 
                                     eval(parse(text = paste0('(',denom_condition,')'))))
    svy_datum = subset(svy_data, !is.na(eval(parse(text = k))) & 
                         !is.na(eval(parse(text=row_strat))) & 
                         eval(parse(text = paste0('(',denom_condition,')'))) & 
                         get(wt_step)!=0)
    # Handle cases where no rows match the filter criteria
    if(nrow(datum)==0)
    {
      datum = analysis_data %>%
        dplyr::filter(!!rlang::parse_expr(denom_condition))
      svy_datum = svy_data
      svy_datum$variables[,k]=0# Set the key variable to 0 if no data matches
    }
  }

  # Calculate degrees of freedom for survey-based estimates, ensuring a minimum value of 1
  degrees_freedom = ifelse(degf(svy_datum)==0,1,degf(svy_datum)-1)

  # Determine the levels for the column stratification variable
  col_strat_var_levels = names(table(data[,col_strat]))
  # Calculate unweighted participant counts
  n_participants = datum %>%
    group_by(eval(parse(text=col_strat)),
             eval(parse(text=row_strat)), .drop = FALSE) %>%
    reframe(participants=n())%>%
    pivot_wider(names_from = `eval(parse(text = col_strat))`, 
                values_from = participants) %>%
    mutate(`eval(parse(text = row_strat))` = as.character(`eval(parse(text = row_strat))`),
           across(contains(col_strat_var_levels), ~coalesce(., 0)),
           Total=eval(parse(text = paste0("`",col_strat_var_levels,"`", 
                                          collapse = '+'))))%>%
    full_join(
      datum %>%
        group_by(eval(parse(text=col_strat)), .drop = FALSE) %>% 
        reframe(participants=n())%>%
        pivot_wider(names_from = `eval(parse(text = col_strat))`, 
                    values_from = participants) %>%
        # Ensure row stratification is treated as a character variable for consistency
        # Replace missing values with 0 for participant counts
        mutate(`eval(parse(text = row_strat))`='Total',
               across(contains(col_strat_var_levels), ~coalesce(., 0)),
               # Calculate the total participants across all column stratification levels
               Total=eval(parse(text = paste0("`",col_strat_var_levels,"`", collapse = '+')))))%>%
    dplyr::filter(!is.na(`eval(parse(text = row_strat))`))# Filter out rows where the row stratification variable is missing
  # Rename the columns to differentiate participant counts
  colnames(n_participants) = c(paste0('0',row_strat),
                               paste0(colnames(n_participants)[-1],'_a'))
  # Calculate weighted participant percentages and confidence intervals
  est_ciprop = svyby(formula, by = ~eval(parse(text=col_strat))+eval(parse(text=row_strat)), 
                     design = svy_datum, FUN = svyciprop, method = "lo", 
                     df = degrees_freedom, vartype = 'ci', na.rm.all = T)%>%
    # Add a row for the total across all column stratification levels
    full_join(svyby(formula, by = ~eval(parse(text=row_strat)), 
                    design = svy_datum, FUN = svyciprop, method = "lo", 
                    df = degrees_freedom, vartype = 'ci', na.rm.all = T)%>%
                mutate(`eval(parse(text = col_strat))` = 'Total'))
  # Calculate overall totals for the column stratification variable
  colstrat_var_est_ciprop = svyby(formula, by = ~eval(parse(text = col_strat)), 
                                  design = svy_datum, FUN = svyciprop, 
                                  method = "lo", df = degrees_freedom, vartype = 'ci', 
                                  na.rm.all = T)#%>%
  # Calculate the overall total estimate and confidence intervals
  total_est_ciprop = svyciprop(formula, design = svy_datum, 
                               method = "lo", df = degrees_freedom, na.rm=T)

  total_est_ciprop = cbind(as.vector(total_est_ciprop),
                           ci_l = as.numeric(attr(total_est_ciprop, "ci")[1]),
                           ci_u=as.numeric(attr(total_est_ciprop, "ci")[2]))%>%
    as.data.frame() %>% 
    add_column(`eval(parse(text = col_strat))` = 'Total')
  colnames(total_est_ciprop)[1] = colnames(colstrat_var_est_ciprop)[2]
  # Combine all the calculated estimates
  combined_est_ciprop = est_ciprop %>% 
    mutate(`eval(parse(text = row_strat))` = as.character(`eval(parse(text = row_strat))`)) %>%
    full_join(colstrat_var_est_ciprop %>% 
                mutate(`eval(parse(text = row_strat))`='Total')) %>%
    full_join(total_est_ciprop %>% 
                mutate(`eval(parse(text = row_strat))`='Total')) #%>%
  # Convert the estimates to percentages and format the output
  combined_est_ciprop[,3:5] = round(100*combined_est_ciprop[,3:5],1)
  eval(parse(text = paste0('combined_est_ciprop[,',3:5,'] = paste0(formatC(combined_est_ciprop[,',3:5,'],format = "f", digits = 1))')))
  # Extract and reshape the point estimates
  point_estimate = combined_est_ciprop[,1:3]
  colnames(point_estimate)=c(col_strat,row_strat,'point_est')
  ci_estimate = cbind(combined_est_ciprop[,1:2], 
                      paste0(combined_est_ciprop[,4],' - ',combined_est_ciprop[,5]))
  colnames(ci_estimate)=c(col_strat,row_strat,'interval')
  ##conversion to wider format
  point_estimate=point_estimate%>%
    pivot_wider(names_from = all_of(col_strat), values_from = point_est)
  colnames(point_estimate) = c(paste0('0',row_strat),paste0(colnames(point_estimate)[-1],'_b'))
  #
  ci_estimate=ci_estimate%>%
    pivot_wider(names_from = all_of(col_strat), values_from = interval)
  colnames(ci_estimate) = c(paste0('0',row_strat),paste0(colnames(ci_estimate)[-1],'_ci'))

  ##Further formatting
  computed_results = n_participants %>%
    mutate_all(as.character)%>% left_join(point_estimate) %>% 
    left_join(ci_estimate)
  summary_table = computed_results %>% dplyr::select(sort(colnames(computed_results)))
  ###
  names_diff = setdiff(c(paste0(col_strat_var_levels,'_',c('a')),
                         paste0(col_strat_var_levels,'_',c('b')),
                         paste0(col_strat_var_levels,'_',c('ci')),
                         'Total_a','Total_b','Total_ci'), 
                       names(summary_table))
  if(length(names_diff)>0)
  {
    eval(parse(text=paste0('summary_table$`',names_diff,'`= NA')))
  }

  s_position = grep(row_strat, row_strat_variables)
  ###
  if(!combine_ind)
  {
    if(s_position==1)
    {
      summary_table = summary_table %>%
                      dplyr::select(all_of(c(paste0('0',row_strat),
                                             sort(c(paste0(col_strat_var_levels,'_',c('a')),
                                                                          paste0(col_strat_var_levels,'_',c('b')),
                                                                          paste0(col_strat_var_levels,'_',c('ci')))),
                                             'Total_a','Total_b','Total_ci')))
    } else{
      summary_table = summary_table[-nrow(summary_table),] %>%
                      dplyr::select(all_of(c(paste0('0',row_strat),
                                             sort(c(paste0(col_strat_var_levels,'_',c('a')),
                                                                          paste0(col_strat_var_levels,'_',c('b')),
                                                                          paste0(col_strat_var_levels,'_',c('ci')))),
                                             'Total_a','Total_b','Total_ci')))
    }
  } else{
    if(s_position==1)
    {
      summary_table = summary_table
    } else {
      summary_table = summary_table[-nrow(summary_table),]
    }

  }
  return(summary_table)
}

# -------------------------------------------------------------------
# Function to split a given number of columns into visually balanced parts
# Used when indicator tables become too wide for a single page.
# The function returns a numeric vector indicating how many columns
# should appear in each split table.
# -------------------------------------------------------------------
frame_split_into_parts = function(num_cols) {
  # If the number of columns is exactly 10, simply return 10 (no further splitting needed)
  if(num_cols==10){return(num_cols)}
  # Initialize an empty vector to store the size of each part
  parts = numeric()
  ## Determine the size of the first part based on the total number of columns
  # If the number of columns is greater than 13, the first part is 10 columns
  # Otherwise, the first part is 7 columns

  first_part = if (num_cols > 13) 10 else 7
  # Add the size of the first part to the parts vector
  parts = c(parts, first_part)
  # Calculate the remaining columns after allocating the first part
  remaining_cols = num_cols - first_part
  ## Determine the number of additional parts required
  # Calculate the number of parts needed by dividing the remaining columns by 9 and rounding up
  num_parts = ceiling(remaining_cols / 9)
  # Calculate the size of each additional part by evenly distributing the remaining columns
  part_size = floor(remaining_cols / num_parts)
  # Loop through each additional part (excluding the last one) to determine its size
  for (i in 1:(num_parts - 1)) {
    # The size of the next part is the smaller value between the calculated part_size and 9
    next_part = min(part_size, 9)
    # Ensure the size of each part is a multiple of 3 (for better visual balance or organization)
    # If the next_part is not a multiple of 3, adjust it upward to the nearest multiple of 3
    next_part = ifelse(next_part %% 3 == 0, next_part, next_part + (3 - next_part %% 3))
    # Add the size of the next part to the parts vector
    parts = c(parts, next_part)
    # Subtract the size of the next part from the remaining columns
    remaining_cols = remaining_cols - next_part
  }
  # The last part takes all the remaining columns (whatever is left)
  parts = c(parts, remaining_cols)
  ## Determine if the number of total parts should be limited based on the number of columns
  # Calculate the ceiling of the number of columns divided by 10 (helps control the number of parts)
  index_ceil = ceiling(num_cols/10)

  if(index_ceil<3){parts = parts[1:index_ceil]}
  return(parts)
}

####################################################################
# Function generating formatted flextables for grouped indicator tables
# Each table may be automatically split into multiple parts when
# the number of columns exceeds page width limits.
####################################################################
flextab_function = function(index =1, table_label ='Men')
{
  ####Defining list split function first::
  list_split_number = function(num = number_columns, max_part = 10) {
    if (num <= max_part) {
      # If num is less than or equal to max_part, return num
      return(num)
    } else {
      # If num is greater than max_part, apply the distribution logic

      # If num is greater than max_part, distribute parts evenly
      times = ceiling(num / max_part)
      quotient = num %/% times
      remainder = num %% times

      # Initialize list to store parts
      parts = numeric(times)

      # Calculate evenly distributed parts
      if (remainder == 0) {
        parts = rep(quotient, times)
      } else {
        parts[1:remainder] = quotient + 1
        parts[(remainder + 1):times] = quotient
      }

      # Ensure preceding parts are multiples of 2 plus 2
      if(length(rev_n_colnames)==1 & i !=demog_section_header)
      {
        for (i in 1:(times - 1)) {
          excess = parts[i] %% 2
          if (excess != 2) {
            parts[i] = parts[i] + (2 - excess)
            parts[times] = parts[times] - (2 - excess)
          }
        }
      }
      # Ensure preceding parts are multiples of 3 plus 1
      if((length(rev_n_colnames)>1 & i !=demog_section_header)|(number_columns>=20 & length(rev_n_colnames)>1))#(number_columns>=20 & length(rev_n_colnames)>1)
      {
        for (i in 1:(times - 1)) {
          excess = parts[i] %% 3
          if (excess != 1) {
            parts[i] = parts[i] + (1 - excess)
            parts[times] = parts[times] - (1 - excess)
          }
        }
      }
      # Adjust the last part to ensure the sum equals num
      parts[times] = parts[times] + num - sum(parts)

      return(parts)
    }
  }
  ##
  frame_split_into_parts = function(num_cols) {

    if(num_cols==10){return(num_cols)}
    parts = numeric()
    ## Determine the size of the first part
    first_part = if (num_cols > 13) 10 else 7
    parts = c(parts, first_part)
    remaining_cols = num_cols - first_part
    ## Determine the number of additional parts
    num_parts = ceiling(remaining_cols / 9)
    # Calculate the size of each part
    part_size = floor(remaining_cols / num_parts)
    # Distribute remaining columns among the parts
    for (i in 1:(num_parts - 1)) {
      next_part = min(part_size, 9)
      # Ensure subsequent parts are multiples of three
      next_part = ifelse(next_part %% 3 == 0, next_part, next_part + (3 - next_part %% 3))
      parts = c(parts, next_part)
      remaining_cols = remaining_cols - next_part
    }
    # The last part takes all remaining columns
    parts = c(parts, remaining_cols)
    ##
    index_ceil = ceiling(num_cols/10)

    if(index_ceil<3){parts = parts[1:index_ceil]}
    return(parts)
  }

  ###########
  extracted_table = extract_table[[index]]
  colnames(extracted_table)[1] = row_strat_variable_titles[1]
  #
  # if(i!='Demographics')
  #{
  n_colnames = grep('_a|Total_Count', colnames(extracted_table),v=T)
  ####
  if(length(n_colnames)>1)
  {
    pairwise_combs = combn(n_colnames,2)
    #
    all_combs = list()
    col_idx = NULL
    for(col_idx in 1:ncol(pairwise_combs))
    {
      all_combs[[col_idx]] = paste0('all(',paste0('extracted_table$`',pairwise_combs[,col_idx],"`", collapse = ' == '),')')
    }

    equivalent_check = eval(parse(text=paste0(do.call('c',all_combs), collapse = ' & ')))
    cols_exclude = n_colnames

    if(equivalent_check)
    {
      excl_colpos = grep(paste0(cols_exclude, collapse = '|'),names(extracted_table))[-1]
      extracted_table = extracted_table %>%dplyr::select(-all_of(cols_exclude[-1]))
      #exc column positions
      if((all(is.na(subtitle2))|all(subtitle2=='')) & i != demog_section_header)
      {
        edited_inline_text = edited_inline_text[-excl_colpos]

      } else if((all(is.na(subtitle2))|all(subtitle2=='')) & i == demog_section_header)
      {
        edited_inline_text = edited_inline_text
      }else{edited_inline_text = edited_inline_text[,-excl_colpos]}

    } else{}
  } else{}
  #}
  ###################Splitting long tables
  number_columns = ncol(extracted_table)
  rev_n_colnames = grep('_a|Total_Count', colnames(extracted_table),v=T)
  #######
  lt = NULL
  inc_num=0
  prev_lt = 0
  split_tables = list()

  split_numbers = list_split_number(num = number_columns)
  ###

  if((number_columns>=20 & length(rev_n_colnames)>1))
  {
    split_numbers = frame_split_into_parts(num = number_columns)
  }
  ###
  colnosplit = cumsum(split_numbers)

  #######
  for(lt in colnosplit)
  {
    # Determine the column range based on the condition
    col_range = if (length(rev_n_colnames) == 1 & number_columns<20) {
      unique(c(1:2, (inc_num + 1):lt))
    } else if(number_columns>=20)
    {
      if(length(rev_n_colnames) == 1)
      {
      unique(c(1:2, (prev_lt + 1):lt))
      }else{unique(c(1, (prev_lt + 1):lt))}
    }else {
      unique(c(1, (inc_num + 1):lt))
    }
    #
    col_range = sort(col_range)
    # Subset the extracted_table using the determined column range
    split_tab = extracted_table[, col_range]

    # Subset the edited_inline_text based on the condition
    if (all(is.na(subtitle2)) | all(subtitle2 == '')) {
      sub_edited_inline_text = edited_inline_text[col_range]
    } else {
      sub_edited_inline_text = edited_inline_text[, col_range]
    }

    #########
    if(all(is.na(subtitle2))|all(subtitle2==''))
    {
      total_pos = grep('Total',split_tab[,1])+3
    } else{total_pos = grep('Total',split_tab[,1])+4}
    ###formatting the sub table
    if(median_compute==TRUE){
      sub_edited_inline_text = gsub(other_language[5,language],
                                    other_language[10,language],
                                    sub_edited_inline_text)
      }
    #
    split_tab[,1][split_tab[,1]=='Total'] = other_language[4,language]

    if(language == 'french')
    {
      split_tab = split_tab %>% as.matrix
      split_tab = gsub('[.]',',',split_tab)
    } else{}
    ##
    ##
    if(language =='arabic')
    {
      pre_sub_edited_table =  rbind(rep(table_title,ncol(split_tab)),
                                    rep(table_label,ncol(split_tab)),sub_edited_inline_text,as.matrix(split_tab)) %>%
                              as.data.frame()%>%rev()
    }else{
      pre_sub_edited_table =  rbind(rep(table_title,ncol(split_tab)),
                                    rep(table_label,ncol(split_tab)),sub_edited_inline_text,as.matrix(split_tab)) %>%
                              as.data.frame()
    }
    ####
    ## Alternative approach to determining lines to colour white
    #Positions of row stratifier titles
    strat_positions = match(c(row_strat_variable_titles,unique('Total',other_language[5,language])), 
                            pre_sub_edited_table[,1])
    lines_above = c(1:strat_positions[1], strat_positions[-1]-1)
    #
    final_hlines = setdiff(1:nrow(pre_sub_edited_table), 
                           c(strat_positions,lines_above, 
                             nrow(pre_sub_edited_table)))
    
    #
    ##
    range_levels = if (row_strat_variables[1] == "agerange") {
      data %>%
        summarise(n = n_distinct(.data[[unique(sub_formatrix$agevar)]], na.rm = TRUE)) %>%
        pull(n)
    } else {
      analysis_data %>%
        summarise(n = n_distinct(.data[[row_strat_variables[1]]], na.rm = TRUE)) %>%
        pull(n)
    }
    
    #
    if(range_levels==1){
      final_hlines = setdiff(1:nrow(pre_sub_edited_table),
                             c(strat_positions[-1],lines_above,
                               nrow(pre_sub_edited_table)))
    }
    
    ####
    sub_edited_table = pre_sub_edited_table %>% flextable() %>% autofit() %>% delete_part(part = "header") %>%
      flextable::style(pr_t=fp_text(font.family='Source Sans Pro'), part = 'all')%>%
      flextable::bold(i = c(1:2,total_pos))%>%
      fontsize(size = 8.5 ,part = "all") %>% border_remove() %>%
      theme_vanilla() %>%
      merge_h(i=1:row_merge) %>%padding(padding = 0, part = "all")%>%
      flextable::align(align = "center", j=1:ncol(split_tab), part = "body")%>%paginate(init = TRUE, hdr_ftr = TRUE)%>%
      hline(i=final_hlines, border = white_border)
    #####
    split_tables [[lt]] = sub_edited_table
    inc_num=inc_num+lt
    prev_lt = lt
  }

  # Filtering out NULL elements
  filtered_list = Filter(function(x) !is.null(x), split_tables)
  return(filtered_list)
}

####################################################################
# Helper functions to sort percentage columns correctly
# Ensures columns appear in numerical order of indicator categories
####################################################################

custom_sort1 = function(name) {
  number = sort(as.numeric(sub("Men_(\\d+)_Percentage", "\\1", name)))
  return(paste0('Men_',number,'_Percentage'))
}
custom_sort2 = function(name) {
  number = sort(as.numeric(sub("Women_(\\d+)_Percentage", "\\1", name)))
  return(paste0('Women_',number,'_Percentage'))
}
custom_sort3 = function(name) {
  number = sort(as.numeric(sub("sex_Total_(\\d+)_Percentage", "\\1", name)))
  return(paste0('sex_Total_',number,'_Percentage'))
}

####################################################################
# Helper function to adjust demographic stratification variables
# Matches user-supplied variables to those in a metadata lookup table
####################################################################
adjust_strat_vars <- function(strat_vars, matched_df) {
  map_chr(strat_vars, function(var) {

    var_match <- matched_df %>%
      filter(str_detect(matched_var, fixed(var))) %>%
      pull(matched_var)

    if (length(var_match) > 0) {
      paste0("demog_", var_match[1])  # take first match (same logic as grep)
    } else {
      var
    }
  })
}

#-----------------------------------------------------------
# Function to generate the factsheet results for one section
# for a single survey round
#-----------------------------------------------------------
factsheet_section_fn = function(sect = unique(fact_sheet_matrix$section)[8])
{
  # Copy analysis dataset
  data = analysis_data
  
  # Subset factsheet matrix for the selected section and order indicators
  section_matrix = fact_sheet_matrix %>% dplyr::filter(section == sect)%>% arrange(factsheet_desc)
  
  ##
  # Extract weight variable name for the section
  no_wt_step = unique(section_matrix$weight_step)[1]
  
  # Extract numeric step identifier (e.g., "Step 1", "Step 2")
  numeric_step = as.numeric(str_extract(no_wt_step, "\\d+"))
  
  # Construct section title with step number
  section_title = c(unique(section_matrix$section),'','','')
  
  
  # Initialise containers
  section_results = NULL
  ind = NULL
  
  #-----------------------------------------------------------
  # Loop through each indicator row in the section matrix
  #-----------------------------------------------------------
  for (ind in 1:nrow(section_matrix))
  {
    sub_matrix = section_matrix[ind,]
    
    # Extract indicator position indexes
    ind_position = as.numeric(do.call('c',strsplit(sub_matrix$ind_position, "[;]")))
    
    # Extract indicator variables
    subset_indicators = do.call('c',strsplit(sub_matrix$indicator_var, "[;]"))[ind_position]
    
    # Indicator types (mean / median / categorical)
    type_indicators = do.call('c',strsplit(sub_matrix$type, "[;]"))[ind_position]
    
    # Denominator condition logic
    #denom_logic = do.call('c',strsplit(sub_matrix$pop_subset, "[;]"))[ind_position]
    denom_logic = if (length(do.call('c',strsplit(sub_matrix$pop_subset, "[;]"))) == 1) {sub_matrix$pop_subset[1]} else {do.call('c',strsplit(sub_matrix$pop_subset, "[;]"))[ind_position]}
    
    # Indicator description
    ind_desc = do.call('c',strsplit(sub_matrix$factsheet_desc, "[;]"))
    
    ###-------------------------------------------------------
    ### Defining survey design structure
    ###-------------------------------------------------------
    
    # Extract survey weight variable
    wt_step = unique(sub_matrix$weight_step)[1]
    
    # Ensure weight variable is numeric
    data[,wt_step] = as.numeric(as.character(data[,wt_step]))
    
    # Replace missing weights with zero to preserve survey design
    data[,wt_step][is.na(data[,wt_step])] = 0
    
    # Create survey design object
    svy_data = svydesign(id=~psu, 
                         weights=~get(wt_step),
                         strata=~stratum, 
                         data=data,nest = T)
    # Correct for finite sample size if fpc exists in the data
    if(fpc_var_check){
      svy_data = svydesign(id=~psu, 
                           weights=~get(wt_step),
                           strata=~stratum, 
                           fpc = ~fpc, 
                           data=data,nest = T)
    }
    ###
    ind_level = NULL
    sub_section_results = NULL
    
    #-----------------------------------------------------------
    # Loop through indicators belonging to the same row
    #-----------------------------------------------------------
    for(ind_level in subset_indicators)
    {
      # Skip indicators with only missing values
      if(!all(is.na(data[[ind_level]])))
      {
        # Extract denominator logic for this indicator
        #denom_condition = denom_logic[grep(ind_level,subset_indicators)]
        denom_condition = if (length(denom_logic) == 1) {denom_logic[1]} else {denom_logic[grep(ind_level,subset_indicators)]}
        
        # Extract full indicator description
        full_ind_desc = ind_desc[grep(ind_level,subset_indicators)]
        
        ##
        # Apply denominator filtering conditions
        if (denom_condition == 'all') {
          
          # Dataset for counting participants
          datum = data %>% filter(!is.na(eval(parse(text = ind_level))) & !is.na(agerange))
          
          # Survey subset used for estimation
          svy_datum = subset(svy_data, !is.na(eval(parse(text = ind_level))) & !is.na(agerange) & get(wt_step)!=0)
          
        } else {
          
          # Apply additional denominator restriction
          datum = data %>% dplyr::filter(!is.na(eval(parse(text = ind_level))) & !is.na(agerange) & eval(parse(text = paste0('(',denom_condition,')'))))
          
          svy_datum = subset(svy_data, !is.na(eval(parse(text = ind_level))) & !is.na(agerange) & eval(parse(text = paste0('(',denom_condition,')'))) & get(wt_step)!=0)
        }
        
        #####
        # Compute degrees of freedom for survey variance estimation
        degrees_freedom = degf(svy_datum)-1
        
        #-----------------------------------------------------------
        # Continuous indicators (mean or median)
        #-----------------------------------------------------------
        if(type_indicators[grep(ind_level,subset_indicators)] == 'mean'|type_indicators[grep(ind_level,subset_indicators)] == 'median')
        {
          #
          # Create formula dynamically
          eval(parse(text = paste0('formula = ~', ind_level)))
          
          # Compute number of participants by sex
          n_participants = datum %>% group_by(sex,.drop=FALSE) %>% reframe(participants=n())%>%
            pivot_wider(names_from = c(sex), values_from = participants) %>%
            mutate(across(contains(c("Men", "Women")), ~coalesce(., 0)), Total=Men+Women)
          
          ##
          # Compute mean and CI by sex
          men_women_est_ciprop = svyby(formula, by = ~sex, design = svy_datum, FUN = svymean, method = "lo", df = degrees_freedom, vartype = 'ci', na.rm = TRUE)%>%
            mutate(ci_l = ifelse(ci_l<0,0,ci_l))
          
          # Compute total estimate
          total_est_ciprop = svymean(formula, design = svy_datum, method = "lo", df = degrees_freedom, na.rm = TRUE) 
          
          # Extract confidence interval
          conf_interval = confint(total_est_ciprop) 
          
          # Prevent negative CI bounds
          conf_interval[conf_interval<0] = 0
          
          ###
          #### Computation of median and IQR
          median_compute = unique(type_indicators)=='median'
          
          if(median_compute==TRUE)
          {
            # Median and IQR by sex
            men_women_est_ciprop = svyby(formula, by = ~sex, design = svy_datum, FUN = svyquantile, quantiles = c(.5,.25,.75), method = "lo", df = degrees_freedom, na.rm = TRUE)[,1:4]
            
            # Median and IQR for total
            median_total_est_ciprop = svyquantile(formula, design = svy_datum, method = "lo", quantiles = c(.5,.25,.75), df = degrees_freedom, ci=FALSE, na.rm = TRUE) 
            
            total_est_ciprop = as.vector(unlist(median_total_est_ciprop)[1])
            
            conf_interval = as.vector(unlist(median_total_est_ciprop)[2:3])
          }
          
          ### Combining estimates into formatted string
          total_est = paste0(formatC(round(as.vector(total_est_ciprop),1),format = "f", digits = 1),'\n(',
                             formatC(round(as.numeric(conf_interval[1]),1),format = "f", digits = 1), ' - ',
                             formatC(round(as.numeric(conf_interval[2]),1),format = "f", digits = 1),')')
          
          ###
          test =
            svyttest(
              as.formula(paste0(ind_level,
                                " ~ sex")),
              design = svy_datum
            )
          
          p.value = as.numeric(test$p.value)
          #
          #Significance mark
          sig_mark = if_else(!is.na(p.value) & p.value < 0.05, '*', '')
          #####
          #delim_char = '\n('
          delim_char1 = paste0('\n(')
          delim_char2 = paste0(sig_mark,'\n(')
          
          mult_n = 1
          
        } else if(type_indicators[grep(ind_level,subset_indicators)] == 'categorical'){
          
          ##
          # Define binary indicator formula
          eval(parse(text=paste0('formula = ~I(',ind_level, '=="',1,'")')))
          
          # Count participants by sex
          n_participants = datum %>% group_by(sex, .drop = FALSE) %>% reframe(participants=n())%>%
            pivot_wider(names_from = c(sex), values_from = participants) %>%
            mutate(across(contains(c("Men", "Women")), ~coalesce(., 0)), Total=Men+Women)
          
          ###
          # Proportion estimates by sex
          men_women_est_ciprop = svyby(formula, by = ~sex, design = svy_datum, FUN = svyciprop, method = "lo", df = degrees_freedom, vartype = 'ci', na.rm = TRUE)
          
          # Total estimate
          total_est_ciprop = svyciprop(formula, design = svy_datum, method = "lo", df = degrees_freedom, na.rm = TRUE) 
          
          ##
          # Format total estimate with CI
          total_CI = paste0(formatC(round(100*as.numeric(attr(total_est_ciprop, "ci")[1]),1),format = "f", digits = 1), ' - ',
                            formatC(round(100*as.numeric(attr(total_est_ciprop, "ci")[2]),1),format = "f", digits = 1))
          #
          total_CI = if_else(grepl('NaN',total_CI,fixed = TRUE),'N/A',total_CI)
          #
          total_est = paste0(formatC(round(100*as.vector(total_est_ciprop),1),format = "f", digits = 1),'%\n(',
                             total_CI,')')
          
          # Formatting total_est based on the denominator value
          total_est = if_else(n_participants[['Total']] < denom_limit, '-', total_est)
          
          ########Chi-square testing
          tab =
            svytable(
              as.formula(paste0("~", ind_level,
                                " + sex")),
              design = svy_datum
            )
          
          if (nrow(tab) < 2 || ncol(tab) < 2  ||   
              sum(rowSums(tab) > 0) < 2 ||
              sum(colSums(tab) > 0) < 2) {
            p.value = NA_real_
          } else {
            
            test =
              svychisq(
                as.formula(paste0("~", ind_level,
                                  " + sex")),
                design = svy_datum,
                statistic = "Chisq",
                simulate.p.value = TRUE
              )
            
            p.value = test$p.value
          }
          
          #Significance mark
          sig_mark = if_else(!is.na(p.value) & p.value < 0.05, '*', '')
          ##
          delim_char1 = paste0('%\n(')
          delim_char2 = paste0('%',sig_mark,'\n(')
          
          mult_n = 100
        }
        
        
        ########Combining estimates by sex
        # Format total estimate with CI
        males_CI = paste0(formatC(round(mult_n*as.numeric(men_women_est_ciprop['Men',3]),1),format = "f", digits = 1), ' - ',
                          formatC(round(mult_n*as.numeric(men_women_est_ciprop['Men',4]),1),format = "f", digits = 1))
        
        females_CI = paste0(formatC(round(mult_n*as.numeric(men_women_est_ciprop['Women',3]),1),format = "f", digits = 1), ' - ',
                          formatC(round(mult_n*as.numeric(men_women_est_ciprop['Women',4]),1),format = "f", digits = 1))
        #
        males_CI = if_else(grepl('NaN',males_CI,fixed = TRUE),'N/A',males_CI)
        females_CI = if_else(grepl('NaN',females_CI,fixed = TRUE),'N/A',females_CI)
        
        #
        males_est = paste0(formatC(round(mult_n*as.numeric(men_women_est_ciprop['Men',2]),1),format = "f", digits = 1),delim_char1,
                           males_CI,')')
        
        females_est = paste0(formatC(round(mult_n*as.numeric(men_women_est_ciprop['Women',2]),1),format = "f", digits = 1),delim_char2,
                             females_CI,')')
        
        # Formatting males_est and females_est based on the denominator values
        males_est = if_else(n_participants[['Men']] < denom_limit, '-', males_est)
        females_est = if_else(n_participants[['Women']] < denom_limit, '-', females_est)
        
        # Combine indicator description and estimates
        combined_results = c(full_ind_desc, total_est,males_est,females_est)
        
        sub_section_results = rbind(sub_section_results,combined_results)    
      }
    } 
    
    # Append subsection results
    section_results = rbind(section_results,sub_section_results) 
    
  }
  
  # Add section title and order indicators alphabetically
  section_results = rbind(section_title,section_results[order(section_results[,1]),])
  
  return(section_results )  
}

#################### Extracting reference parameters for calibrating CVD risk
# The reference dataset is stored as risk_ref_data.dta and contains
# calibration parameters (intercepts and slopes) used to adjust CVD risk models.
# These parameters are country-specific, sex-specific, and year-specific.

# Define the reference year used for calibration
ref_year = 2017 # 2017 is the latest possible year in the CVD risk database and thus used by default

# Load the reference dataset and filter to the country of interest (CVD_ISO)
# and the defined reference year. Only the relevant calibration variables are kept.
risk_ref_data = haven::read_dta('scripts/functions/risk_ref_data.dta') %>%
  dplyr::filter(ccode == CVD_ISO & year == ref_year) %>%
  dplyr::select(
    sex,
    cal2_m1_cons_ep_crbv,   # intercept for cerebrovascular disease risk model
    cal2_m1_slope_ep_crbv,  # slope for cerebrovascular disease risk model
    cal2_m1_cons_ep_chdmi,  # intercept for coronary heart disease / myocardial infarction model
    cal2_m1_slope_ep_chdmi  # slope for coronary heart disease / myocardial infarction model
  )

####
# Extract calibration parameters for CRBV (cerebrovascular disease) models

# Intercept for males
int_males_crbv = risk_ref_data %>%
  dplyr::filter(sex == 1) %>%
  pull(cal2_m1_cons_ep_crbv)

# Intercept for females
int_females_crbv = risk_ref_data %>%
  dplyr::filter(sex == 2) %>%
  pull(cal2_m1_cons_ep_crbv)

# Slope for males
slope_males_crbv = risk_ref_data %>%
  dplyr::filter(sex == 1) %>%
  pull(cal2_m1_slope_ep_crbv)

# Slope for females
slope_females_crbv = risk_ref_data %>%
  dplyr::filter(sex == 2) %>%
  pull(cal2_m1_slope_ep_crbv)

# Extract calibration parameters for CHDMI (coronary heart disease / myocardial infarction)

# Intercept for males
int_males_chdmi = risk_ref_data %>%
  dplyr::filter(sex == 1) %>%
  pull(cal2_m1_cons_ep_chdmi)

# Intercept for females
int_females_chdmi = risk_ref_data %>%
  dplyr::filter(sex == 2) %>%
  pull(cal2_m1_cons_ep_chdmi)

# Slope for males
slope_males_chdmi = risk_ref_data %>%
  dplyr::filter(sex == 1) %>%
  pull(cal2_m1_slope_ep_chdmi)

# Slope for females
slope_females_chdmi = risk_ref_data %>%
  dplyr::filter(sex == 2) %>%
  pull(cal2_m1_slope_ep_chdmi)

################### -------------------------------###################
# FUNCTIONS TO SUPPORT GENERATION OF NUMBERS FOR NARRATIVES IN LLMS
# These functions are used in scripts 4–8 to compute numerical summaries
# and generate automated narrative descriptions of survey results.
################### -------------------------------###################

##########################################################
## LLM connection settings
##########################################################
# The narrative report (script 5) and the comparative report (script 7) can
# draft text with an LLM. Choose the provider and model per survey in
# survey_config.R with llm_provider and llm_model:
#
#   llm_provider   model used when llm_model = ""
#   "groq"         openai/gpt-oss-120b
#   "openai"       gpt-6.2-sol
#   "claude"       claude-opus-5-5
#   "gemini"       gemini-4-hydrogen
#   "openrouter"   openai/gpt-oss-120b
#
# OpenRouter is one account and key for models from many companies: set
# llm_model to any model name from https://openrouter.ai/models, e.g.
# "anthropic/claude-sonnet-5-5".
#
# ("anthropic" also works for "claude", and "google" for "gemini".)
# These defaults were current in December 2026. Providers retire models over
# time: if a call fails because the model is not found, set llm_model in
# survey_config.R to a current model from the provider's list:
#   Groq:   https://console.groq.com/docs/models
#   OpenAI: https://developers.openai.com/api/docs/models
#   Claude: https://platform.claude.com/docs/en/about-claude/models/overview
#   Gemini: https://ai.google.dev/gemini-api/docs/models
#   OpenRouter: https://openrouter.ai/models
#
# API keys live only in the .Renviron file in the project folder (next to
# STEPS.Rproj), which git ignores; the main script creates it if missing.
# The key goes in one line, LLM_API_KEY=..., holding the key of the
# provider chosen in survey_config.R. Never write a key into a script or
# survey_config.R.
#
# Provider, model and retry settings are set in the survey's survey_config.R;
# the defaults below apply if a setting is missing there.

if (!exists("llm_provider")) llm_provider = "groq"
if (!exists("llm_base_url")) llm_base_url = "" # "" = the provider's address below
if (!exists("llm_model")) llm_model = ""
if (!exists("llm_max_retries")) llm_max_retries = 5
if (!exists("llm_max_wait_seconds")) llm_max_wait_seconds = 120
if (!exists("llm_timeout_seconds")) llm_timeout_seconds = 300
# Longest answer, in tokens. Generous, because newer models also spend output
# tokens on reasoning before they answer.
if (!exists("llm_max_tokens")) llm_max_tokens = 16000

# Known providers: address, and model used when llm_model is ""
llm_providers = list(
  groq = list(
    base_url = "https://api.groq.com/openai/v1",
    default_model = "openai/gpt-oss-120b"
  ),
  openai = list(
    base_url = "https://api.openai.com/v1",
    default_model = "gpt-6.2-sol"
  ),
  claude = list(
    base_url = "https://api.anthropic.com/v1",
    default_model = "claude-opus-5-5"
  ),
  gemini = list(
    base_url = "https://generativelanguage.googleapis.com/v1beta",
    default_model = "gemini-4-hydrogen"
  ),
  openrouter = list(
    base_url = "https://openrouter.ai/api/v1",
    default_model = "openai/gpt-oss-120b"
  )
)

llm_provider = tolower(trimws(llm_provider))
if (llm_provider == "anthropic") llm_provider = "claude"
if (llm_provider == "google") llm_provider = "gemini"
if (!llm_provider %in% names(llm_providers)) {
  stop("Unknown llm_provider '", llm_provider, "' in survey_config.R. Use one of: ",
       paste0('"', names(llm_providers), '"', collapse = ", "),
       call. = FALSE)
}
llm_base_url = if (nzchar(llm_base_url)) sub("/+$", "", llm_base_url) else llm_providers[[llm_provider]]$base_url

# API key: LLM_API_KEY in the .Renviron file (the key of the chosen provider)
api_key = trimws(Sys.getenv("LLM_API_KEY"))
if (api_key %in% c("INSERT API KEY HERE", "your-key-here")) api_key = ""
# use_llm = FALSE in survey_config.R: no LLM calls, placeholder text instead
if (!exists("use_llm")) use_llm = TRUE
if (!isTRUE(use_llm)) api_key = ""
llm_key_available = nzchar(api_key)

## Model: the one set in survey_config.R, or the provider's default
selected_model = if (nzchar(llm_model)) llm_model else llm_providers[[llm_provider]]$default_model

if (llm_key_available) {
  message("LLM: provider '", llm_provider, "', model '", selected_model, "'",
          if (nzchar(llm_model)) "." else " (default; set llm_model in survey_config.R to choose another).")
}

##########################################################
## Requests and answers for each provider's API
##########################################################
# Builds the request (address, headers, body) for one prompt
llm_build_request = function(prompt_text, model, max_tokens,
                             provider = llm_provider, base_url = llm_base_url, key = api_key) {
  user_message = list(list(role = "user", content = prompt_text))

  if (provider == "claude") {
    # Anthropic Messages API. Current Claude models choose their own sampling
    # settings, so temperature/top_p are not sent.
    body = list(model = model, max_tokens = max_tokens, messages = user_message)
    headers = c(`x-api-key` = key, `anthropic-version` = "2026-10-21")
    # Newest models: if a safety check declines, the API retries on a
    # suitable model by itself
    if (grepl("^claude-(opus-5|opus-5-5|sonnet-5-5|fable-5-[12])$", model)) {
      body$fallbacks = "default"
      headers = c(headers, `anthropic-beta` = "server-side-fallback-2026-07-01")
    }
    return(list(url = paste0(base_url, "/messages"), headers = headers, body = body))
  }

  if (provider == "gemini") {
    # Gemini generateContent API
    body = list(
      contents = list(list(role = "user", parts = list(list(text = prompt_text)))),
      generationConfig = list(maxOutputTokens = max_tokens)
    )
    return(list(url = paste0(base_url, "/models/", model, ":generateContent"),
                headers = c(`x-goog-api-key` = key), body = body))
  }

  # OpenAI-style Chat Completions API (Groq, OpenAI, OpenRouter)
  body = list(model = model, messages = user_message)
  if (provider == "openai") {
    # Current OpenAI models reject max_tokens and custom temperature/top_p
    body$max_completion_tokens = max_tokens
  } else if (provider == "openrouter") {
    # Many different models: leave sampling settings to each model
    body$max_tokens = max_tokens
  } else {
    body$max_tokens = max_tokens
    body$temperature = 0.7
    body$top_p = 0.9
  }
  list(url = paste0(base_url, "/chat/completions"),
       headers = c(Authorization = paste("Bearer", key)), body = body)
}

# Takes the text out of a successful (HTTP 200) answer. Stops if the answer
# has no text, e.g. because the provider's safety check declined the prompt.
llm_extract_text = function(result, provider = llm_provider) {
  if (provider == "claude") {
    if (identical(result$stop_reason, "refusal")) {
      stop("Claude declined to answer this prompt (stop_reason 'refusal').", call. = FALSE)
    }
    texts = unlist(lapply(result$content, function(block) if (identical(block$type, "text")) block$text))
  } else if (provider == "gemini") {
    candidate = if (length(result$candidates) > 0) result$candidates[[1]] else NULL
    parts = candidate$content$parts
    # Leave out the model's reasoning ("thought") parts
    texts = unlist(lapply(parts, function(part) if (!isTRUE(part$thought)) part$text))
    if (length(texts) == 0) {
      why = c(result$promptFeedback$blockReason, candidate$finishReason)
      stop("Gemini returned no text", if (length(why)) paste0(" (", paste(why, collapse = ", "), ")"),
           ".", call. = FALSE)
    }
  } else {
    texts = result$choices[[1]]$message$content
  }
  text = paste(texts, collapse = "")
  if (!nzchar(text)) stop("The LLM returned an empty answer.", call. = FALSE)
  text
}

##########################################################
## LLM wrapper function to connect to the provider and
## plug into the LLMs to generate narrative text
##########################################################
llm_wrapper_connect = function(prompt_text, model = selected_model, max_tokens = llm_max_tokens,
                               max_retries = llm_max_retries) {

  if (!isTRUE(use_llm)) {
    return(paste("[Placeholder text: the LLM is switched off (use_llm = FALSE in",
                 "survey_config.R). Set use_llm = TRUE to draft this text with an LLM.]"))
  }

  if (!llm_key_available) {
    stop("No LLM API key found for llm_provider '", llm_provider, "'. Scripts 5 and 7 need one to ",
         "draft report text. Put your ", llm_provider, " key in the .Renviron file in the ",
         "project folder as LLM_API_KEY=your-key, save it and restart R. ",
         "Or set use_llm = FALSE in survey_config.R to write placeholder text instead.", call. = FALSE)
  }
  if (is.null(model) || is.na(model) || !nzchar(model)) {
    stop("No LLM model selected. Set llm_model in survey_config.R.", call. = FALSE)
  }

  # Ensuring UTF-8 encoding to avoid warning
  request = llm_build_request(enc2utf8(prompt_text), model, max_tokens)

  # Function to send request (network errors are returned, not thrown)
  make_request = function() {
    tryCatch(
      httr::POST(
        url = request$url,
        httr::add_headers(.headers = c(request$headers, `Content-Type` = "application/json")),
        body = jsonlite::toJSON(request$body, auto_unbox = TRUE),
        httr::timeout(llm_timeout_seconds)
      ),
      error = function(e) e
    )
  }

  attempt = 1
  repeat {
    response = make_request()

    if (inherits(response, "error")) {
      status = NA
      reason = paste("network error:", conditionMessage(response))
      wait_time = 5 * 2^(attempt - 1)
    } else {
      status = httr::status_code(response)
      if (status == 200) {
        result = httr::content(response, as = "parsed", encoding = "UTF-8")
        return(llm_extract_text(result))
      }
      error_msg = tryCatch(httr::content(response, as = "parsed", encoding = "UTF-8"),
                           error = function(e) httr::content(response, as = "text", encoding = "UTF-8"))
      error_text = if (is.list(error_msg) && !is.null(error_msg$error$message)) {
        error_msg$error$message
      } else {
        paste(as.character(error_msg), collapse = " ")
      }
      is_rate_limit = status == 429 ||
        (is.list(error_msg) && identical(error_msg$error$code, "rate_limit_exceeded"))

      if (is_rate_limit) {
        reason = "rate limit hit"
        wait_time = 10 # fallback wait in case parsing fails
        retry_after = suppressWarnings(as.numeric(httr::headers(response)[["retry-after"]]))
        if (length(retry_after) == 1 && !is.na(retry_after)) {
          wait_time = retry_after
        } else if (grepl("try again in ([0-9.]+)s", error_text)) {
          wait_time = as.numeric(sub(".*try again in ([0-9.]+)s.*", "\\1", error_text))
        }
      } else if (status >= 500) {
        reason = paste0("server error (HTTP ", status, ")")
        wait_time = 5 * 2^(attempt - 1)
      } else {
        # Bad key, bad model, bad request: retrying will not help
        hint = if (status == 404 || grepl("model", error_text, ignore.case = TRUE)) {
          paste0(" Check llm_model ('", model, "') in survey_config.R against the provider's current models.")
        } else if (status %in% c(401, 403)) {
          paste0(" Check the API key, and that it is a key for llm_provider '", llm_provider, "'.")
        } else ""
        stop("LLM API call failed (HTTP ", status, "): ", error_text, hint, call. = FALSE)
      }
    }

    if (attempt > max_retries) {
      stop(sprintf("LLM API call failed after %d retries (%s). Try again later, or raise llm_max_retries in survey_config.R.",
                   max_retries, reason), call. = FALSE)
    }

    wait_time = min(wait_time, llm_max_wait_seconds)
    message(sprintf("LLM %s. Waiting %.1f seconds before retry %d of %d...",
                    reason, wait_time, attempt, max_retries))
    Sys.sleep(wait_time)
    attempt = attempt + 1
  }
}

##################
## Helper function for translation into another language
##################
llm_translate = function(text) {
  llm_wrapper_connect(
    paste0(
      "Translate into ", language,
      #" only if the text is not already in English. ",
      #"If it is already in English, return it exactly as provided. ",
      "The text to be translated is:\n",
      text,'\n\n',
      #"Otherwise return the text exactly the way it is if already in English.
      "Do not add any notes, explanations, introductions, or extra words.
      Provided just the needed text only."
    )
  )
}

#######
# Function to generate translated section headers used in the report
translated_header_fn = function(lang = language){
if(lang!='english')
{
  translated_background_header <<- llm_translate("Background")
  translated_measures_header   <<- llm_translate("Survey Measures")
  translated_findings_header   <<- llm_translate("Findings")
  translates_charts_headr <<- llm_translate("Charts")
  translated_ref_list <<- llm_translate("Reference List")
  translated_figure_label <<- llm_translate("Figure")
  translated_table_label <<- llm_translate("Table")
} else{
  translated_background_header <<- "Background"
  translated_measures_header   <<- "Survey Measures"
  translated_findings_header   <<- "Findings"
  translated_ref_list <<- "Reference List"
  translates_charts_headr <<- "Charts"
  translated_figure_label <<- "Figure"
  translated_table_label <<- "Table"
}
}

########### Function to generate numbers for reporting for single/current survey round
# These functions are used in script 5 to compute indicator estimates
# and produce structured outputs used for narrative generation.

# Supporting functions:
# rev_compute_indicator
# rev_compute_wide_tab
# rev_compute_pvalue
# rev_analyse_indicator

# -------------------------------
# Indicator computation function
# -------------------------------
rev_compute_indicator = function(ind_level, type_indicators, subset_indicators) {
  ind_type = tolower(type_indicators[grep(ind_level, subset_indicators)][1])
  if (is.na(ind_type)) stop("Indicator type not found for: ", ind_level)

  formula = as.formula(paste0("~", ind_level))
  fun = switch(ind_type,
                "mean" = function(x, design, ...) svymean(x, design = design, na.rm = TRUE),#, deff = TRUE
                "median" = function(x, design, ...) svyquantile(x, design = design, quantiles = 0.5, ci = TRUE, na.rm = TRUE),
                "categorical" = function(x, design, ...) svyciprop(x, design = design, method = "logit", level = 0.95, na.rm = TRUE),
                stop("Unknown indicator type: ", ind_type)
  )

  list(fun = fun, formula = formula, type = ind_type)
}

# -------------------------------
# Compute wide table with 95% CI
# -------------------------------
rev_compute_wide_tab = function(indicator, svy_datum, strat = NULL) {
  #
  by_formula = as.formula(if (is.null(strat)) "~svy_year" else paste0("~", strat, "+ svy_year"))

  df = svyby(
    indicator$formula,
    by = by_formula,
    design = svy_datum,
    FUN = indicator$fun,
    vartype = c("ci"),
    keep.var = TRUE,
    level = 0.95,
    na.rm = TRUE
  ) %>% as.data.frame()

  # Add stratifier/category columns
  if (!is.null(strat)) {
    names(df)[1] = "category"
    df = df %>% mutate(stratifier = strat)
  } else {
    df = df %>% mutate(stratifier = "Total", category = "Total")
  }

  # Identify estimate and CI columns dynamically
  ind_name = as.character(indicator$formula[[2]])
  est_col = grep(paste0("^", ind_name, "$"), names(df), value = TRUE)
  lower_col = grep("ci_l|ci.low|ci_lw|ci_lwr|ci_lower", names(df), value = TRUE, ignore.case = TRUE)
  upper_col = grep("ci_u|ci.high|ci_upp|ci_upper", names(df), value = TRUE, ignore.case = TRUE)

  if (length(lower_col) == 0) lower_col = NA
  if (length(upper_col) == 0) upper_col = NA

  df = df %>%
    mutate(
      estimate = if (!is.na(est_col)) .data[[est_col]] else NA_real_,
      ci_low = if (!is.na(lower_col)) .data[[lower_col]] else NA_real_,
      ci_high = if (!is.na(upper_col)) .data[[upper_col]] else NA_real_
    )

  # Convert categorical to percentage
  if (indicator$type == "categorical") {
    df = df %>% mutate(across(c(estimate, ci_low, ci_high), ~ . * 100))
  }

  # Keep only relevant columns
  df = df %>% dplyr::select(stratifier, category, svy_year, estimate, ci_low, ci_high)

  # Pivot to wide format by survey year
  df_wide = df %>%
    pivot_wider(
      names_from = svy_year,
      values_from = c(estimate, ci_low, ci_high),
      names_sep = "_"
    )

  df_wide
}

# -------------------------------
# Compute p-value for association with stratifier
# -------------------------------
rev_compute_pvalue = function(ind_level, indicator, svy_datum, strat_col = NULL) {
  if (is.null(strat_col)) return(NA_real_)
  if (length(unique(svy_datum$variables[[strat_col]])) <= 1) return(NA_real_)

  p = tryCatch({
    if (indicator$type %in% c("mean", "median")) {
      formula = as.formula(paste0(ind_level, " ~ ", strat_col))
      fit = svyglm(formula, design = svy_datum)
      coef_test = regTermTest(fit, strat_col)
      coef_test$p
    } else if (indicator$type == "categorical") {
      svy_datum$variables[[ind_level]] = factor(svy_datum$variables[[ind_level]])
      test = svychisq(as.formula(paste0("~", ind_level, " + ", strat_col)),
                      design = svy_datum,statistic = "Chisq",simulate.p.value = TRUE)
      test$p.value
    } else {
      NA_real_
    }
  }, error = function(e) NA_real_)

  round(p, 4)
}

# -------------------------------
# Analyse indicator across stratifiers and totals
# -------------------------------
rev_analyse_indicator = function(ind_level, type_indicators, subset_indicators, svy_datum,
                                  sect, section_title, grp_tab_title, ind_subtitle, arrange_num,
                                  sub_section_text, background_text) {
  indicator = rev_compute_indicator(ind_level, type_indicators, subset_indicators)

  # Stratified results
  strat_results = lapply(narrative_strat, function(s) {
    ##NOTE Recheck this stratification substitution for agerange
    if(s == "agerange"){strat = s}
    ##
    df = rev_compute_wide_tab(indicator, svy_datum, strat = s)
    pval = rev_compute_pvalue(ind_level, indicator, svy_datum, strat_col = s)

    df %>% mutate(
      p_value = pval,
      significance = ifelse(!is.na(pval) & pval < 0.05, "Significant", "Not significant")
    )
  }) %>% bind_rows()

  # Total (no stratifier)
  total_results = rev_compute_wide_tab(indicator, svy_datum) %>%
    mutate(p_value = NA_real_, significance = NA_character_)

  # Combine and add metadata
  bind_rows(total_results, strat_results) %>%
    mutate(
      sect = sect,###
      section_title = section_title,
      grp_tab_title = grp_tab_title,
      ind_subtitle = ind_subtitle,
      arrange_num = arrange_num,
      sub_section_text = sub_section_text,
      background_text = background_text
    ) %>%
    dplyr::select(sect, section_title, grp_tab_title, ind_subtitle, stratifier, category, everything())
}

# -------------------------------
# Compute all indicators for a section
# -------------------------------
rev_comp_numbers = function(sect) {
  data = analysis_data #
  section_matrix = reporting_matrix %>% filter(section == sect)
  section_results = NULL

  for (i in 1:nrow(section_matrix)) {
    #print(i)
    sub_matrix = section_matrix[i,]
    subset_indicators = strsplit(sub_matrix$indicator_var, ";")[[1]]
    type_indicators = strsplit(sub_matrix$type, ";")[[1]]
    denom_logic = strsplit(sub_matrix$pop_subset, ";")[[1]]

    grp_tab_title = sub_matrix$table_title
    tab_subtitle1 = strsplit(sub_matrix$subtitle1, ";")[[1]]
    tab_subtitle2 = sub_matrix$subtitle2 %>% strsplit(";") %>% 
      unlist() %>% 
      strsplit(":") %>% 
      unlist()
    arrange_num = sub_matrix$arrange_num
    sub_section_text = sub_matrix$sub_section_text
    background_text = sub_matrix$background
    section_title = sub_matrix$section_title#[1]
    ##
    agegrp_var = unique(sub_matrix$agevar)
    ##

    if (!all(is.na(tab_subtitle2))) tab_subtitle1 = tab_subtitle2

    ####Defining survey design structure
    wt_step = unique(sub_matrix$weight_step)[1]
    data[,wt_step] = as.numeric(as.character(data[,wt_step]))
    ##Setting arbitrary weights 0 to missing survey weights: This is later to preserve the design during analysis
    data[,wt_step][is.na(data[,wt_step])] = 0
    svy_data = svydesign(id=~psu, 
                         weights=~get(wt_step),
                         strata=~stratum, 
                         data=data,nest = T)
    # Correct for finite sample size if fpc exists in the data
    if(fpc_var_check){
      svy_data = svydesign(id=~psu, 
                           weights=~get(wt_step),
                           strata=~stratum, 
                           fpc = ~fpc, 
                           data=data,nest = T)
    }
    
    for (ind_level in subset_indicators) {
      #print(ind_level)
      if(!all(is.na(analysis_data[[ind_level]])))
      {
        ind_position = grep(ind_level, subset_indicators)
        #denom_condition = denom_logic[ind_position]
        denom_condition = if (length(denom_logic) == 1) {denom_logic[1]} else {denom_logic[grep(ind_level,subset_indicators)]}
        ind_subtitle = tab_subtitle1[ind_position]
        # Subset data
        if (denom_condition == "all") {
          svy_datum = subset(svy_data, !is.na(eval(parse(text = ind_level))) & 
                               !is.na(get(agegrp_var)) & get(wt_step)!=0)
        } else {
          svy_datum = subset(svy_data, !is.na(eval(parse(text = ind_level))) & 
                               !is.na(get(agegrp_var)) & get(wt_step)!=0 &
                                eval(parse(text = paste0("(", denom_condition, ")"))))
        }
        # Denominator computation
        total_n = nrow(svy_datum$variables)
        #
        comb_rslts = rev_analyse_indicator(ind_level, type_indicators, subset_indicators, svy_datum,
                                            sect, section_title, grp_tab_title, ind_subtitle, arrange_num,
                                            sub_section_text, background_text)%>%
        # Adding total per indicator to assess robustness of the computed estimates
                     mutate(total_n = total_n)
        #
        section_results = bind_rows(section_results, comb_rslts)
      }else{}
    }
  }

  return(section_results)
}

# ============================================================
# FUNCTION: Replace consecutive duplicate values with blanks
# Useful for table formatting
# ============================================================
blank_consecutive_duplicates = function(x) {
  x[c(FALSE, x[-1] == x[-length(x)])] = ""
  x
}

# ============================================================
# FUNCTION: Generate indicator numbers for infographics
# ============================================================
gen_numbers_fn = function(sect = unique(infographic_matrix$section)[2])
{
  data = analysis_data

  section_matrix = infographic_matrix %>% dplyr::filter(section == sect)
  ##
  no_wt_step = unique(section_matrix$weight_step)[1]
  numeric_step = as.numeric(str_extract(no_wt_step, "\\d+"))

  ####
  section_results = NULL
  ind = NULL

  for (ind in 1:nrow(section_matrix))
  {
    #print(ind)
    sub_matrix = section_matrix[ind,]

    #
    subset_indicators = do.call('c',strsplit(sub_matrix$indicator_var, "[;]"))
    type_indicators = do.call('c',strsplit(sub_matrix$type, "[;]"))
    denom_logic = do.call('c',strsplit(sub_matrix$pop_subset, "[;]"))
    ####Defining survey design structure
    wt_step = unique(sub_matrix$weight_step)[1]
    data[,wt_step] = as.numeric(as.character(data[,wt_step]))
    ##Setting arbitrary weights 0 to missing survey weights: This is later to preserve the design during analysis
    data[,wt_step][is.na(data[,wt_step])] = 0
    svy_data = svydesign(id=~psu, 
                         weights=~get(wt_step),
                         strata=~stratum, 
                         data=data,nest = T)
    # Correct for finite sample size if fpc exists in the data
    if(fpc_var_check){
      svy_data = svydesign(id=~psu, 
                           weights=~get(wt_step),
                           strata=~stratum, 
                           fpc = ~fpc, 
                           data=data,nest = T)
    }
    
    ###
    ind_level = NULL
    sub_section_results = NULL

    for(ind_level in subset_indicators)
    {
      if(!all(is.na(analysis_data[[ind_level]])))
      {
        #denom_condition = denom_logic[grep(ind_level,subset_indicators)]
        denom_condition = if (length(denom_logic) == 1) {denom_logic[1]} else {denom_logic[grep(ind_level,subset_indicators)]}
        #
        if (denom_condition == 'all') {
          datum = data %>% 
            dplyr::filter(!is.na(eval(parse(text = ind_level))) & !is.na(agerange))
          svy_datum = subset(svy_data, !is.na(eval(parse(text = ind_level))) & 
                               !is.na(agerange) & get(wt_step)!=0)
        } else {
          datum = data %>% 
            dplyr::filter(!is.na(eval(parse(text = ind_level))) & 
                            !is.na(agerange) & eval(parse(text = paste0('(',denom_condition,')'))))
          svy_datum = subset(svy_data, !is.na(eval(parse(text = ind_level))) & 
                               !is.na(agerange) & get(wt_step)!=0 & 
                               eval(parse(text = paste0('(',denom_condition,')'))))
        }

        #####
        degrees_freedom = degf(svy_data)-1

        if(type_indicators[grep(ind_level,subset_indicators)] == 'mean'|type_indicators[grep(ind_level,subset_indicators)] == 'median')
        {
          #
          eval(parse(text = paste0('formula = ~', ind_level)))
          ####
          eval(parse(text = paste0('results_',all_stratifiers,' = svyby(formula, by = ~',all_stratifiers,',design = svy_datum, FUN = svymean,
                                 method = "lo", df = degrees_freedom,keep.var=FALSE)')))
          ##
          eval(parse(text = paste0('colnames(results_',all_stratifiers,') =c("col1","col2")')))
          ##
          eval(parse(text = paste0('comb_rslts = ','rbind(',paste0('results_',all_stratifiers, collapse = ","),')')))
          #
          total_est_ciprop = svymean(formula, design = svy_datum, method = "lo", df = degrees_freedom)

          ##
          comb_rslts = rbind(cbind(ind_level,comb_rslts)%>% as.data.frame() %>%
                               mutate(col1 = as.character(col1),
                                      col2 = as.character(col2)),
                             c(ind_level,"Total",total_est_ciprop[1]))

          ####Computation of median and IQR
          median_compute = unique(type_indicators)=='median'
          if(median_compute==TRUE)
          {
            ###
            eval(parse(text = paste0('results_',all_stratifiers,' = svyby(formula, by = ~',all_stratifiers,
            ',design = svy_datum, FUN = svyquantile,
                                 method = "lo", df = degrees_freedom,keep.var=FALSE, quantiles = .5)[,1:2]')))
            ##
            eval(parse(text = paste0('colnames(results_',all_stratifiers,') =c("col1","col2")')))
            ##
            eval(parse(text = paste0('comb_rslts = ','rbind(',paste0('results_',all_stratifiers, collapse = ","),')')))
            ###
            total_est_ciprop = svyquantile(formula, design = svy_datum, method = "lo", 
                                           quantiles = 0.5, df = degrees_freedom)[[1]][1]

            ##
            comb_rslts = rbind(cbind(ind_level,comb_rslts)%>% as.data.frame() %>%
                                 mutate(col1 = as.character(col1),
                                        col2 = as.character(col2)),
                               c(ind_level,"Total",total_est_ciprop[1]))
          }

        } else if(type_indicators[grep(ind_level,subset_indicators)] == 'categorical'){
          ##
          eval(parse(text=paste0('formula = ~I(',ind_level, '=="',1,'")')))

          ###
          eval(parse(text = paste0('results_',all_stratifiers,
          ' = svyby(formula, by = ~',all_stratifiers,
          ',design = svy_datum, FUN = svyciprop,
                                 method = "lo", df = degrees_freedom,keep.var=FALSE)')))
          ##
          eval(parse(text = paste0('colnames(results_',all_stratifiers,') =c("col1","col2")')))
          ##
          eval(parse(text = paste0('comb_rslts = ','rbind(',paste0('results_',all_stratifiers, collapse = ","),')')))
          #
          total_est_ciprop = svyciprop(formula, design = svy_datum, method = "lo", df = degrees_freedom)

          ##
          comb_rslts = rbind(cbind(ind_level,comb_rslts)%>% as.data.frame() %>%
                               mutate(col1 = as.character(col1),
                                      col2 = as.character(col2)),
                             c(ind_level,"Total",total_est_ciprop[1]))
        }
        ########Combining estimates
        sub_section_results = rbind(sub_section_results,comb_rslts)
      }else{}
    }

    section_results = rbind(section_results,sub_section_results)

  }
  return(section_results)
}


# ============================================================
# UTILITY: Convert column to specified data type safely
# ============================================================
convert_to_target_class = function(x, target_class) {
  # Get the appropriate 'as.' function (eg as.numeric, as.factor)
  conversion_function = match.fun(paste0("as.", target_class))
  # Apply the conversion
  return(conversion_function(x))
}

# ============================================================
# UTILITY: Normalise weight step variables in dataset
# ============================================================
normalize_wstep_vars = function(datum, prefix = "wstep", postfix = "_norm") {

  # Find all columns starting with the prefix
  wstep_vars = grep(paste0("^", prefix), names(datum), value = TRUE)
  # If no matching columns, return dataset as is
  if (length(wstep_vars) == 0) return(datum)
  # Normalise and store with postfix
  datum %>%
    dplyr::mutate(
      dplyr::across(
        all_of(wstep_vars),
        ~ .x / sum(.x, na.rm = TRUE),
        .names = "{.col}{postfix}"
      )
    )
}


########### Function to generate numbers for reporting for comparative analysis between survey rounds
# These functions are used in script 6 - 7 to compute indicator estimates
# and produce structured outputs.

# Supporting functions:
# rev_compute_indicator
# rev_compute_wide_tab
# rev_compute_pvalue
# rev_analyse_indicator
# -------------------------------
# Function: compute_indicator
# -------------------------------
# Purpose: Determines the type of an indicator (mean, median, categorical)
#          and returns the corresponding survey function and formula for computation.

compute_indicator = function(ind_level, type_indicators, subset_indicators, design) {
  ind_type = tolower(type_indicators[grep(ind_level, subset_indicators)][1])
  if (is.na(ind_type)) stop("Indicator type not found for: ", ind_level)

  formula = as.formula(paste0("~", ind_level))
  fun = switch(ind_type,
               "mean" = function(x, design, ...) svymean(x, design = design, na.rm = TRUE),
               "median" = function(x, design, ...) svyquantile(x, design = design, quantiles = 0.5, ci = FALSE, na.rm = TRUE),
               "categorical" = function(x, design, ...) svyciprop(x, design = design, method = "lo", level = 0, na.rm = TRUE),
               stop("Unknown indicator type: ", ind_type)
  )

  list(fun = fun, formula = formula, type = ind_type)
}

# -------------------------------
# Function: compute_wide_tab
# -------------------------------
# Purpose: Compute indicator estimates across survey years and optionally stratified,
#          then reshape results into wide format with change between last two years.

compute_wide_tab = function(indicator, svy_datum, strat = NULL) {
  by_formula = as.formula(if (is.null(strat)) "~svy_year" else paste0("~", strat, "+ svy_year"))

  df = svyby(
    indicator$formula,
    by = by_formula,
    design = svy_datum,
    FUN = indicator$fun,
    keep.var = FALSE
  ) %>% as.data.frame()

  is_categorical = indicator$type == "categorical"

  if (!is.null(strat)) {
    colnames(df)[1:3] = c("category", "svy_year", "statistic")
    df = mutate(df, stratifier = strat)
  } else {
    colnames(df)[1:2] = c("svy_year", "statistic")
    df = mutate(df, stratifier = "Total", category = "Total")
  }

  if (is_categorical) {
    df = df %>% mutate(statistic = as.numeric(statistic) * 100)
  }

  df_wide = df %>%
    pivot_wider(names_from = svy_year, values_from = statistic) %>%
    mutate(across(tail(names(.), 2), ~ round(as.numeric(.), 0)))

  last_cols = tail(names(df_wide), 2)
  df_wide = df_wide %>%
    mutate(change = as.numeric(.data[[last_cols[2]]]) - as.numeric(.data[[last_cols[1]]]))

  df_wide %>% mutate(across(everything(), as.character))
}

# -------------------------------
# Function: compute_pvalue
# -------------------------------
# Purpose: Compute p-value for difference in indicator between survey years,
#          optionally within a stratified group.

compute_pvalue = function(ind_level, indicator, svy_datum, strat_col = NULL, strat_val = NULL) {
  # Subset survey design if stratifier provided
  subset_design = if (!is.null(strat_col) && !is.null(strat_val)) {
    subset(svy_datum, get(strat_col) == strat_val)
  } else {
    svy_datum
  }

  # Checking if subset has any observations
  if (nrow(subset_design$variables) == 0) return(NA_real_)

  # Compute p-value
  p = tryCatch({
    if (indicator$type %in% c("mean", "median")) {
      subset_design$variables[[ind_level]] = as.numeric(subset_design$variables[[ind_level]])
      test = svyttest(as.formula(paste0(ind_level, " ~ svy_year")), design = subset_design)
      test$p.value
    } else if (indicator$type == "categorical") {
      subset_design$variables[[ind_level]] = factor(subset_design$variables[[ind_level]])
      test = svychisq(as.formula(paste0("~", ind_level, "+ svy_year")), design = subset_design, statistic = "Chisq",simulate.p.value = TRUE)
      test$p.value
    } else {
      NA_real_
    }
  }, error = function(e) NA_real_)

  round(p, 4)
}

# -------------------------------
# Function: analyse_indicator
# -------------------------------
# Purpose: Wrapper to compute indicator estimates with stratifiers, totals,
#          p-values, significance, and attach reporting metadata.

analyse_indicator = function(ind_level, type_indicators, subset_indicators, svy_datum, sect,section_title, grp_tab_title,
                             ind_subtitle,arrange_num,sub_section_text,background_text,estimate_type) {
  indicator = compute_indicator(ind_level, type_indicators, subset_indicators, svy_datum)

  # Stratified results
  strat_results = lapply(comp_stratifiers, function(s) {
    df = compute_wide_tab(indicator, svy_datum, strat = s)
    df = df %>% rowwise() %>%
      mutate(
        p_value = compute_pvalue(ind_level, indicator, svy_datum, strat_col = s, strat_val = category),
        significance_of_change = case_when(
          #change == 0 ~ "No change",
          !is.na(p_value) & p_value < 0.05 ~ "Significant",
          is.na(p_value) | p_value >= 0.05 |change == 0 ~ "Not significant",
          TRUE ~ NA_character_
        )
      ) %>% ungroup()
    df
  }) %>% bind_rows()

  # Totals
  total_results = compute_wide_tab(indicator, svy_datum)
  total_results = total_results %>% rowwise() %>%
    mutate(
      p_value = compute_pvalue(ind_level, indicator, svy_datum),
      significance_of_change = case_when(
        #change == 0 ~ "No change",
        !is.na(p_value) & p_value < 0.05 ~ "Significant",
        is.na(p_value) | p_value >= 0.05 |change == 0 ~ "Not significant",
        TRUE ~ NA_character_
      )
    ) %>% ungroup()

  bind_rows(total_results, strat_results) %>%
    mutate(
      sect = sect,
      section_title = section_title,
      grp_tab_title = grp_tab_title,
      ind_subtitle = ind_subtitle,
      arrange_num = arrange_num,
      sub_section_text = sub_section_text,
      background_text = background_text,
      estimate_type = estimate_type
    ) %>%
    dplyr::select(sect, grp_tab_title, ind_subtitle, stratifier, category, everything())
}

# -------------------------------
# Function: comp_numbers
# -------------------------------
# Purpose: Main function to compute all indicators for a given section.
comp_numbers = function(sect) {
  data = combined_dataset
  section_matrix = comparative_reporting_matrix %>% filter(section == sect)
  #########
  section_results = NULL

  for (i in 1:nrow(section_matrix)) {
    sub_matrix = section_matrix[i,]
    subset_indicators = strsplit(sub_matrix$indicator_var, ";")[[1]]
    type_indicators = strsplit(sub_matrix$type, ";")[[1]]
    denom_logic = strsplit(sub_matrix$pop_subset, ";")[[1]]

    grp_tab_title = sub_matrix$table_title
    tab_subtitle1 = strsplit(sub_matrix$subtitle1, ";")[[1]]
    tab_subtitle2 = sub_matrix$subtitle2 %>% 
      strsplit(";") %>% unlist() %>% 
      strsplit(":") %>% unlist()
    arrange_num = sub_matrix$arrange_num
    sub_section_text = sub_matrix$sub_section_text
    section_title = sub_matrix$section_title
    background_text = sub_matrix$background
    var_type = strsplit(sub_matrix$type, ";")[[1]][1]
    estimate_type = if_else(var_type == 'categorical','Percentage',var_type)
    

    if (!all(is.na(tab_subtitle2))) tab_subtitle1 = tab_subtitle2
    ###
    ####Defining survey design structure
    wt_step = unique(sub_matrix$weight_step)[1]
    data[,wt_step] = as.numeric(as.character(data[,wt_step]))
    ##Setting arbitrary weights 0 to missing survey weights: This is later to preserve the design during analysis
    data[,wt_step][is.na(data[,wt_step])] = 0
    svy_data = svydesign(id=~psu_year, 
                         weights=~get(wt_step),
                         strata=~strata_year, 
                         data=data,nest = T)
    # Correct for finite sample size if fpc exists in the data
    if(fpc_var_check & fpc_var_check2){
      svy_data = svydesign(id=~psu_year, 
                           weights=~get(wt_step),
                           strata=~strata_year, 
                           fpc = ~fpc,
                           data=data,nest = T)    
      }
    ###

    for (ind_level in subset_indicators) {
      if(!all(is.na(data[[ind_level]])))
      {
        #print(ind_level)
        ind_position = grep(ind_level, subset_indicators)
        #denom_condition = denom_logic[ind_position]
        denom_condition = if (length(denom_logic) == 1) {denom_logic[1]} else {denom_logic[grep(ind_level,subset_indicators)]}
        ind_subtitle = tab_subtitle1[ind_position]

        # Subset data
        if (denom_condition == "all") {
          svy_datum = subset(svy_data, !is.na(eval(parse(text = ind_level))) & !is.na(agerange))
        } else {
          svy_datum = subset(svy_data, !is.na(eval(parse(text = ind_level))) & !is.na(agerange) &
                               eval(parse(text = paste0("(", denom_condition, ")"))) & get(wt_step)!=0)
        }

        comb_rslts = analyse_indicator(ind_level, type_indicators, subset_indicators, svy_datum,
                                       sect,section_title, grp_tab_title, ind_subtitle,arrange_num,sub_section_text,background_text,estimate_type)
        #Denominator computation
        total_n = nrow(svy_datum$variables %>% 
                         dplyr::filter(svy_year == sort(unique(svy_year)[1])))
        
        section_results = bind_rows(section_results, 
                                    comb_rslts %>% mutate(total_n = total_n))
      }else{}
    }
  }

  return(section_results)
}

# -------------------------------
# Function: add_grey_header
# -------------------------------
# Purpose: Create a grey header row for comparative factsheet using flextable
add_grey_header = function(text, doc_width_in_inches = 7.3, min_row_height = NULL) {
  df = data.frame(text = text, stringsAsFactors = FALSE)

  header_row = flextable(df) %>%
    delete_part(part = "header") %>%
    set_table_properties(layout = "fixed", width = 1) %>%
    width(j = 1, width = doc_width_in_inches) %>%
    flextable::align(i = 1, j = 1, align = "left", part = "body") %>%
    bg(i = 1, j = 1, bg = "#D9D9D9") %>%
    flextable::bold(i = 1, j = 1) %>%
    fontsize(i = 1, j = 1, size = 12) %>%
    padding(i = 1, j = 1, padding.top = 2, padding.bottom = 2) %>%
    border_remove()  # REMOVE ALL BORDERS

  if (!is.null(min_row_height)) {
    header_row = height(header_row, height = min_row_height, part = "body")
  }
  return(header_row)
}

# -------------------------------
# Function: chart_function
# -------------------------------
# Purpose: Generate combined trend and change charts for a given indicator group

chart_function = function(indicator_group = unique(sec_report_matrix$grp_tab_title)[1])
{
  ###Indicator type
  type_data = comparative_reporting_matrix %>% 
    dplyr::filter(table_title == indicator_group)%>%
    dplyr::select(type)
  
  ind_type = strsplit(type_data$type, ";")[[1]][1]
  
  #####
  test_data = sec_report_matrix %>%
    dplyr::filter(grp_tab_title == indicator_group) %>%
    group_by(grp_tab_title) %>%
    mutate(flag = n_distinct(ind_subtitle, na.rm = TRUE) <= 1) %>%
    ungroup()%>%
    dplyr::filter((flag == TRUE & (category %in% c('Total','Men','Women'))) |
                    (flag == FALSE & (category == 'Total')))%>%
    mutate(across(matches("^\\d{4}$"), as.numeric),
           change = as.numeric(change),
           max_value = pmax(!!!dplyr::select(., matches("^\\d{4}$")), na.rm = TRUE),
           num_category = recode(category, "Total" = 1, "Men" = 2, "Women" = 3),
           category_level = paste0(ind_subtitle, ": ", num_category),
           category_label = paste0(ind_subtitle, ": ", category)
    ) %>%
    rowwise() %>%
    mutate(category = factor(category_level,
                             levels = category_level,
                             labels = ifelse(language == "english", category_label, llm_translate(category_label))
    ),
    category = gsub('NA:|NA :|NA :| NA:| NA :| NA :','',category),
    category = ifelse(flag == TRUE, 
                      gsub('.*:','',category),
                      gsub(':.*','',category))
    ) %>%
    ungroup()%>%
    mutate(category = factor(category,
                             levels = unique(category),
                             labels = unique(category)))
  
  # === Prepare Plot Data ===
  main_plot_data = dplyr::select(test_data, category, matches("^\\d{4}$"), change)
  
  test_df_long = main_plot_data %>%
    dplyr::select(-change) %>%
    pivot_longer(-category)
  
  # === Plot 1: Trend Plot ===
  nudge_value=.6
  num_height = length(unique(test_df_long$category))
  
  p1 = ggplot(test_df_long, aes(x = value, y = category)) +
    geom_line(aes(group = category), color = "#E7E7E7", linewidth = 5) +
    geom_point(aes(color = name), size = 6.5) +
    theme_minimal() +
    theme(
      legend.position = "bottom",
      legend.text = element_text(size = 15),
      axis.text.y = element_text(color = "black", size = 15),
      axis.text.x = element_text(color = "#989898", size = 13.5),
      #plot.title = element_text(size = 25, face = "bold"),
      axis.title = element_blank(),
      panel.grid = element_blank()
    ) +
    scale_color_manual(values = c("#436685", "purple")) +
    #scale_x_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%"))+
    guides(color = guide_legend(title = NULL))
  
  if(ind_type == 'categorical')
  {
    p1 = p1 + scale_x_continuous(limits = c(0, 100), labels = function(x) paste0(x, "%"))
  } else{}
  
  # === Prepare Gap Data ===
  df_gap = test_data %>%
    mutate(
      change_label = ifelse(change <= 0, change, paste0("+", change)),
      indicator_type = ind_type, report_signf = report_signf,
      #
      change_label = ifelse(indicator_type =='categorical',paste0(change_label,'%'),change_label),
      #
      change_label = ifelse(report_signf =='Yes' &
                              significance_of_change == 'Significant',
                            paste0(change_label,'‡'),change_label)
    )
  
  # === Plot 2: Change Labels ===
  #lab_change = ""
  lab_change = "▲"
  
  p_gap = ggplot(df_gap, aes(x = change, y = category)) +
    geom_text(aes(x = 0, label = change_label),
              fontface = "bold", size = 5) +
    geom_text(aes(x = 0, y = num_height), label = lab_change,
              nudge_y = .5, fontface = "bold", size = 5) +
    theme_void() +
    coord_cartesian(xlim = c(-.0, 0.0), ylim = c(1, num_height)) +
    theme(
      plot.margin = margin(0, 0, 0, 0),
      panel.background = element_rect(fill = "#EFEFE3", color = "#EFEFE3"),
      legend.position = "none"
    ) #+
  #scale_color_manual(values = c("darkgoldenrod", "red", "green"))
  
  # === Combine Plots ===
  chart_title = ifelse(language == "english",
                       unique(test_data$grp_tab_title),
                       llm_translate(unique(test_data$grp_tab_title)))
  
  ##Chart position
  #chart_position = grep(paste0("^",unique(test_data$grp_tab_title),"$"),indicator_groups)
  chart_position = which(indicator_groups %in% unique(test_data$grp_tab_title))
  mod_title = as.character(paste0(chart_position,': ',chart_title))
  #p1 = p1 + coord_cartesian(clip = "off")
  p_whole = p1 + p_gap +
    plot_layout(design = c(
      patchwork::area(l = 0, r = 43, t = 0, b = 1),
      patchwork::area(l = 44, r = 52, t = 0, b = 1)
    )) +
    plot_annotation(
      title = mod_title,
      theme = theme(
        plot.title = element_textbox_simple(
          halign = 0.5,         # center align
          size = 20,
          face = "bold",
          lineheight = 1.1,
          margin = margin(t = 6, b = 6),
          width = unit(1, "npc")  # ensures it fits within the plot width
        ),
        plot.margin = margin(15, 15, 10, 15),
        plot.title.position = "plot"  # keeps title within the chart area
      )
    ) &
    theme(plot.margin = margin(15, 15, 15, 15))
  
  print(p_whole)
}
# -------------------------------
# Function: infog_search_vars
# -------------------------------
# Purpose: Search for rows with relevant indicators for infographic generation

infog_search_vars = function(ind_var = 'selected', ind_group) {
  
  # Create a regex pattern by collapsing variable names with OR operator
  pattern = paste(tolower(ind_var), collapse="|")
  
  # Search for pattern within the logical expression string
  found = grepl(pattern, ind_group)
  
  # Return TRUE if any variable is detected, otherwise FALSE
  return(found)
}


############################################################
## FUNCTION TO GENERATE COMPARATIVE FACTSHEET SECTION
############################################################

# This function computes the results used in a comparative
# factsheet section. It:
# - extracts indicators defined in the factsheet matrix
# - calculates weighted survey estimates
# - computes confidence intervals
# - performs significance testing between survey years
# - formats results for inclusion in the factsheet table

comp_factsheet_section_fn = function(sect = unique(comparative_fact_sheet_matrix$section)[1], sex_val = NULL)
{
  
  ##########################################################
  ## INITIALIZE DATA AND SECTION METADATA
  ##########################################################
  
  # Use the combined dataset containing all survey rounds
  data = combined_dataset
  
  # Extract rows corresponding to the requested section
  section_matrix = comparative_fact_sheet_matrix %>%
    dplyr::filter(section == sect) %>%
    arrange(factsheet_desc)
  
  # Extract survey weight variable used for the section
  wt_step = unique(section_matrix$weight_step)[1]
  
  # Extract numeric step number from weight variable name
  numeric_step = as.numeric(str_extract(wt_step, "\\d+"))
  
  # Create formatted section title for output table
  section_title = c(unique(section_matrix$section),'','','')
  
  
  ##########################################################
  ## INITIALIZE OUTPUT OBJECTS
  ##########################################################
  
  section_results = NULL
  ind = NULL
  
  
  ##########################################################
  ## LOOP THROUGH INDICATORS IN SECTION
  ##########################################################
  
  for (ind in 1:nrow(section_matrix))
  {
    
    # Extract indicator definition for the current row
    sub_matrix = section_matrix[ind,]
    
    # Determine indicator positions when multiple indicators exist
    ind_position = as.numeric(do.call('c',strsplit(sub_matrix$ind_position, "[;]")))
    
    # Extract indicators included in the section
    subset_indicators = do.call('c',strsplit(sub_matrix$indicator_var, "[;]"))[ind_position]
    
    # Extract indicator types (mean / median / categorical)
    type_indicators = do.call('c',strsplit(sub_matrix$type, "[;]"))[ind_position]
    
    # Extract denominator conditions
    #denom_logic = do.call('c',strsplit(sub_matrix$pop_subset, "[;]"))[ind_position]
    denom_logic = if (length(do.call('c',strsplit(sub_matrix$pop_subset, "[;]"))) == 1) {sub_matrix$pop_subset[1]} else {do.call('c',strsplit(sub_matrix$pop_subset, "[;]"))[ind_position]}
    
    # Extract indicator descriptions used in factsheet
    ind_desc = do.call('c',strsplit(sub_matrix$factsheet_desc, "[;]"))
    
    
    ########################################################
    ## DEFINE SURVEY DESIGN
    ########################################################
    
    # Extract weight variable for the indicator
    wt_step = unique(sub_matrix$weight_step)[1]
    
    # Ensure survey weights are numeric
    data[,wt_step] = as.numeric(as.character(data[,wt_step]))
    
    # Replace missing weights with 0 to preserve design structure
    data[,wt_step][is.na(data[,wt_step])] = 0
    
    # Create survey design object
    svy_data = svydesign(
      id=~psu_year,
      weights=~get(wt_step),
      strata=~strata_year,
      data=data,
      nest = TRUE
    )
    # Correct for finite sample size if fpc exists in the data
    if(fpc_var_check & fpc_var_check2){
      svy_data = svydesign(id=~psu_year, 
                           weights=~get(wt_step),
                           strata=~strata_year, 
                           fpc = ~fpc,
                           data=data,nest = T)    
    }
    
    ########################################################
    ## LOOP THROUGH INDICATOR LEVELS
    ########################################################
    
    ind_level = NULL
    sub_section_results = NULL
    
    for(ind_level in subset_indicators)
    {
      # Extract denominator condition for this indicator
      #denom_condition = denom_logic[grep(ind_level,subset_indicators)]
      denom_condition = if (length(denom_logic) == 1) {denom_logic[1]} else {denom_logic[grep(ind_level,subset_indicators)]}
      
      # Extract indicator description
      full_ind_desc = ind_desc[grep(ind_level,subset_indicators)]
      
      ######################################################
      ## APPLY DENOMINATOR CONDITIONS
      ######################################################
      
      if (denom_condition == 'all') {
        
        datum = data %>%
          filter(!is.na(eval(parse(text = ind_level))) &
                   !is.na(agerange))
        
        svy_datum = subset(
          svy_data,
          !is.na(eval(parse(text = ind_level))) &
            !is.na(agerange) &
            get(wt_step)!=0
        )
        
      } else {
        
        datum = data %>%
          dplyr::filter(
            !is.na(eval(parse(text = ind_level))) &
              !is.na(agerange) &
              eval(parse(text = paste0('(',denom_condition,')')))
          )
        
        svy_datum = subset(
          svy_data,
          !is.na(eval(parse(text = ind_level))) &
            !is.na(agerange) &
            eval(parse(text = paste0('(',denom_condition,')'))) &
            get(wt_step)!=0
        )
      }
      
      ######################################################
      ## APPLY sex_val parameter input
      ######################################################
      if(!is.null(sex_val))
      {
        datum = datum %>% dplyr::filter(sex == sex_val)
        svy_datum = subset(svy_datum, sex == sex_val)
      } else{}
      
      ######################################################
      ## COMPUTE SURVEY ESTIMATES
      ######################################################
      
      degrees_freedom = degf(svy_datum)-1
      
      
      ######################################################
      ## NUMERIC INDICATORS (MEAN / MEDIAN)
      ######################################################
      
      if(type_indicators[grep(ind_level,subset_indicators)] == 'mean' |
         type_indicators[grep(ind_level,subset_indicators)] == 'median')
      {
        
        eval(parse(text = paste0('formula = ~', ind_level)))
        
        # Compute survey means and confidence intervals
        if (nrow(svy_datum$variables) == 0 ||
            sum(!is.na(svy_datum$variables[[ind_level]])) == 0) {
          
          # No usable observations: return NA values
          svyr_est_ciprop = data.frame(
            svy_year = sort(unique(combined_dataset$svy_year)),
            value = NA_real_,
            ci_l = NA_real_,
            ci_u = NA_real_
          )
          
          colnames(svyr_est_ciprop)[2] = ind_level
          
        } else {
          
          # Compute survey means and confidence intervals
          svyr_est_ciprop =
            svyby(
              formula,
              by = ~svy_year,
              design = svy_datum,
              FUN = svymean,
              method = "lo",
              vartype = "ci"
            ) %>%
            mutate(ci_l = ifelse(ci_l < 0, 0, ci_l))
          
          ####################################################
          ## MEDIAN AND IQR CALCULATION
          ####################################################
          
          median_compute = unique(type_indicators)=='median'
          
          if(median_compute==TRUE)
          {
            svyr_est_ciprop =
              svyby(
                formula,
                by = ~svy_year,
                design = svy_datum,
                FUN = svyquantile,
                quantiles = c(.5,.25,.75),
                method = "lo"
              )[,1:4]
          }
        }
        
        ####################################################
        ## T-TEST BETWEEN SURVEY YEARS
        ####################################################
        
        svy_datum$variables[[ind_level]] =
          as.numeric(svy_datum$variables[[ind_level]])
        
        test =
          svyttest(
            as.formula(paste0(ind_level,
                              " ~ as.factor(svy_year)")),
            design = svy_datum
          )
        
        p.value = as.numeric(test$p.value)
        
        delim_char = '\n('
        mult_n = 1
        change_delim = ''
        
        
        ######################################################
        ## CATEGORICAL INDICATORS
        ######################################################
        
      } else if(type_indicators[grep(ind_level,subset_indicators)] == 'categorical'){
        
        eval(parse(text=paste0(
          'formula = ~I(',ind_level, '=="',1,'")')))
        
        if (nrow(svy_datum$variables) == 0 ||
            sum(!is.na(svy_datum$variables[[ind_level]])) == 0) {
          
          # No usable observations: return NA values
          svyr_est_ciprop = data.frame(
            svy_year = sort(unique(combined_dataset$svy_year)),
            value = NA_real_,
            ci_l = NA_real_,
            ci_u = NA_real_
          )
          
          colnames(svyr_est_ciprop)[2] = ind_level
          
        } else {
          
          # Compute survey %s and confidence intervals
          svyr_est_ciprop =
            svyby(
              formula,
              by = ~svy_year,
              design = svy_datum,
              FUN = svyciprop,
              method = "lo",
              vartype = 'ci'
            )
        }     
        
        delim_char = '%\n('
        mult_n = 100
        change_delim = '%'
        
        
        ####################################################
        ## CHI-SQUARE TEST FOR CHANGE
        ####################################################
        
        svy_datum$variables[[ind_level]] =
          factor(svy_datum$variables[[ind_level]])
        
        tab =
          svytable(
            as.formula(paste0("~", ind_level,
                              " + svy_year")),
            design = svy_datum
          )
        
        if (nrow(tab) < 2 || ncol(tab) < 2 ||   
            sum(rowSums(tab) > 0) < 2 ||
            sum(colSums(tab) > 0) < 2) {
          p.value = NA_real_
        } else {
          
          test =
            svychisq(
              as.formula(paste0("~", ind_level,
                                " + svy_year")),
              design = svy_datum,
              statistic = "Chisq",
              simulate.p.value = TRUE
            )
          
          p.value = test$p.value
        }
      }
      
      
      ######################################################
      ## FORMAT RESULTS
      ######################################################
      
      colnames(svyr_est_ciprop)=c("svy_year",ind_level,"ci_l","ci_u")
      
      all_years =
        data.frame(
          svy_year =
            sort(unique(combined_dataset$svy_year))
        )
      
      svyr_est_ciprop =
        all_years %>%
        left_join(svyr_est_ciprop, by = "svy_year") %>%
        mutate(across(-svy_year,
                      ~ tidyr::replace_na(., 0)))
      
      
      ######################################################
      ## CALCULATE CHANGE BETWEEN SURVEYS
      ######################################################
      
      change_est_ciprop =
        round(mult_n*as.numeric(svyr_est_ciprop[2,ind_level]),1) -
        round(mult_n*as.numeric(svyr_est_ciprop[1,ind_level]),1)
      
      significance =
        ifelse(!is.na(p.value) &
                 as.numeric(p.value) < 0.05,
               '*','')
      
      change_est_ciprop =
        paste0(
          formatC(change_est_ciprop,
                  format = "f", digits = 1),
          change_delim,
          significance
        )
      
      
      ######################################################
      ## COMBINE ESTIMATES INTO OUTPUT FORMAT
      ######################################################
      
      svyr_est1 =
        paste0(
          formatC(round(mult_n*as.numeric(svyr_est_ciprop[1,2]),1),
                  format = "f", digits = 1),
          delim_char,
          formatC(round(mult_n*as.numeric(svyr_est_ciprop[1,3]),1),
                  format = "f", digits = 1),
          ' - ',
          formatC(round(mult_n*as.numeric(svyr_est_ciprop[1,4]),1),
                  format = "f", digits = 1),
          ')'
        )
      
      svyr_est2 =
        paste0(
          formatC(round(mult_n*as.numeric(svyr_est_ciprop[2,2]),1),
                  format = "f", digits = 1),
          delim_char,
          formatC(round(mult_n*as.numeric(svyr_est_ciprop[2,3]),1),
                  format = "f", digits = 1),
          ' - ',
          formatC(round(mult_n*as.numeric(svyr_est_ciprop[2,4]),1),
                  format = "f", digits = 1),
          ')'
        )
      
      combined_results =
        c(full_ind_desc,svyr_est1,svyr_est2,change_est_ciprop)
      
      sub_section_results =
        rbind(sub_section_results,combined_results)
    }
    
    section_results =
      rbind(section_results,sub_section_results)
  }
  
  
  ##########################################################
  ## FINAL OUTPUT TABLE
  ##########################################################
  
  section_results =
    rbind(
      section_title,
      section_results[order(section_results[,1]),]
    )
  
  return(section_results)
}


###Function to format outputs from comp_factsheet_section_fn
comp_factsheet_formatting = function(fct_table = factsheet_table, fact_label = other_language[11,language])
{
  # Assign column names to the final table
  colnames(fct_table) = c(
    fact_label,
    survey_yrs[1],
    survey_yrs[2],
    other_language[12,language]
  )
  
  # Convert table to matrix for easier manipulation
  fct_table = as.matrix(fct_table)
  
  # Remove numbering prefixes (e.g., "1. ", "2. ") from indicator labels
  fct_table[,1] = gsub("^\\d+\\.\\s*", "", fct_table[,1])
  
  
  ##########################################################
  ## IDENTIFY SECTION HEADER ROWS
  ##########################################################
  
  # Convert to dataframe and create row index variable
  fct_table = fct_table %>%
    as.data.frame() %>%
    mutate(row_numbers = 1:n())
  
  # Remove default row names
  rownames(fct_table) = NULL
  
  # Identify rows where the second survey year column is empty.
  # These correspond to section headers in the factsheet.
  eval(parse(text = paste0(
    "extract_rows = (fct_table %>%",
    " dplyr::filter(`",survey_yrs[2],"`=='') %>%",
    " dplyr::select(row_numbers))$row_numbers"
  )))
  
  #
  if(language == 'french')
  {
    fct_table = fct_table %>% as.matrix
    fct_table = gsub('[.]',',',fct_table)
    fct_table = fct_table %>% as.data.frame()
  } else{}
  
  ##########################################################
  ## FINAL TABLE CLEANING
  ##########################################################
  
  # Remove temporary row_numbers column
  fct_table = fct_table %>%
    dplyr::select(-row_numbers)
  
  # change * footnote markers to † since * is used to indicate 
  # significant differences in comparison fact sheet
  fct_table[, 1] <- gsub("\\*", "†", fct_table[, 1])
  
  ##########################################################
  ## FORMAT TABLE USING FLEXTABLE
  ##########################################################
  if(language =='arabic'){j_cols = 1:3} else{j_cols = 2:4}
  # Convert the results table into a formatted flextable
  flex_factsheet =
    fct_table %>%
    flextable() %>%
    autofit() %>%
    
    # Apply consistent font style
    flextable::style(
      pr_t = fp_text(font.size=10,
                     font.family='Source Sans Pro'),
      part = 'all'
    ) %>%
    
    # Bold section headers
    flextable::bold(i = c(1,extract_rows)) %>%
    # Header styling
    bg(bg="white",i=1,part="header") %>%
    theme_box() %>%
    # Center numeric columns
    flextable::align(align = "center", j = j_cols, part = "all") %>%
    # Reduce font size slightly for compact layout
    fontsize(size = 9 ,part = "all") %>%
    # Merge section header rows across all columns
    merge_h_range(i=extract_rows, j1=1,j2=4) %>%
    # Adjust column widths
    width(j = j_cols, 4.3, unit = "in") %>%
    # Apply header background color
    bg(bg="#339966",i=1,part="header") %>%
    # Apply background color to section rows
    bg(bg="#C9DDF3",i=extract_rows,part="body") %>%
    # Set header text color
    color(color = "white", part = 'header') %>%
    # Reduce cell padding
    padding(padding = 0, part = "all") %>%
    # Allow table pagination in Word
    paginate()
  
  
  return(flex_factsheet)
}



# # Assign column names to the final table
# colnames(factsheet_table) = c(
#   other_language[11,language],
#   survey_yrs[1],
#   survey_yrs[2],
#   other_language[12,language]
# )
# 
# # Convert table to matrix for easier manipulation
# factsheet_table = as.matrix(factsheet_table)
# 
# # Remove numbering prefixes (e.g., "1. ", "2. ") from indicator labels
# factsheet_table[,1] = gsub("^\\d+\\.\\s*", "", factsheet_table[,1])
# 
# 
# ##########################################################
# ## IDENTIFY SECTION HEADER ROWS
# ##########################################################
# 
# # Convert to dataframe and create row index variable
# factsheet_table = factsheet_table %>%
#   as.data.frame() %>%
#   mutate(row_numbers = 1:n())
# 
# # Remove default row names
# rownames(factsheet_table) = NULL
# 
# # Identify rows where the second survey year column is empty.
# # These correspond to section headers in the factsheet.
# eval(parse(text = paste0(
#   "extract_rows = (factsheet_table %>%",
#   " dplyr::filter(`",survey_yrs[2],"`=='') %>%",
#   " dplyr::select(row_numbers))$row_numbers"
# )))
# 
# #
# if(language == 'french')
# {
#   factsheet_table = factsheet_table %>% as.matrix
#   factsheet_table = gsub('[.]',',',factsheet_table)
#   factsheet_table = factsheet_table %>% as.data.frame()
# } else{}
# 
# ##########################################################
# ## FINAL TABLE CLEANING
# ##########################################################
# 
# # Remove temporary row_numbers column
# factsheet_table = factsheet_table %>%
#   dplyr::select(-row_numbers)
# 
# # change * footnote markers to † since * is used to indicate 
# # significant differences in comparison fact sheet
# factsheet_table[, 1] <- gsub("\\*", "†", factsheet_table[, 1])
# 
# ##########################################################
# ## FORMAT TABLE USING FLEXTABLE
# ##########################################################
# if(language =='arabic'){j_cols = 1:3} else{j_cols = 2:4}
# # Convert the results table into a formatted flextable
# flex_fact_sheet =
#   factsheet_table %>%
#   flextable() %>%
#   autofit() %>%
#   
#   # Apply consistent font style
#   flextable::style(
#     pr_t = fp_text(font.size=10,
#                    font.family='Source Sans Pro'),
#     part = 'all'
#   ) %>%
#   
#   # Bold section headers
#   bold(i = c(1,extract_rows)) %>%
#   # Header styling
#   bg(bg="white",i=1,part="header") %>%
#   theme_box() %>%
#   # Center numeric columns
#   align(align = "center", j = j_cols, part = "all") %>%
#   # Reduce font size slightly for compact layout
#   fontsize(size = 9 ,part = "all") %>%
#   # Merge section header rows across all columns
#   merge_h_range(i=extract_rows, j1=1,j2=4) %>%
#   # Adjust column widths
#   width(j = j_cols, 4.3, unit = "in") %>%
#   # Apply header background color
#   bg(bg="#339966",i=1,part="header") %>%
#   # Apply background color to section rows
#   bg(bg="#C9DDF3",i=extract_rows,part="body") %>%
#   # Set header text color
#   color(color = "white", part = 'header') %>%
#   # Reduce cell padding
#   padding(padding = 0, part = "all") %>%
#   # Allow table pagination in Word
#   paginate()

########################################################################
# Infographic pages and figures in the narrative report (scripts 4 and 5)
########################################################################

# -----------------------------------------------------------
# Function: export_infographic_pages
# Uses Excel (Windows) to print each infographic sheet to one A4 PDF page
# (in pdf_dir) and to copy it as a vector picture (EMF, in output_dir) for
# the Word report. If combined_pdf is a file name, all pages are also put
# together, in sheet order, into that one PDF.
# Returns a data frame (sheet, section_pattern, pdf, file), or NULL when
# Excel is not available.
# -----------------------------------------------------------
export_infographic_pages = function(workbook, data_file, sheets, output_dir, pdf_dir = output_dir,
                                    combined_pdf = NULL) {

  if (.Platform$OS.type != "windows") {
    message("Infographic pages skipped: they need Microsoft Excel on Windows.")
    return(NULL)
  }
  if (!requireNamespace("pdftools", quietly = TRUE) || !requireNamespace("magick", quietly = TRUE)) {
    message("Infographic pages skipped: install the pdftools and magick packages.")
    return(NULL)
  }

  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  dir.create(pdf_dir, showWarnings = FALSE, recursive = TRUE)
  unlink(list.files(c(output_dir, pdf_dir), pattern = "\\.(pdf|png|emf)$", full.names = TRUE))

  # PowerShell script that drives Excel
  ps_file = tempfile(fileext = ".ps1")
  writeLines(c(
    'param([string]$Workbook, [string]$DataFile, [string]$OutDir, [string]$EmfDir, [string]$Sheets)',
    '$ErrorActionPreference = "Stop"',
    '# Saves the picture (EMF) that Excel put on the clipboard to a file',
    'Add-Type -TypeDefinition @"',
    'using System; using System.Runtime.InteropServices;',
    'public class StepsEmf {',
    '  [DllImport("user32.dll")] static extern bool OpenClipboard(IntPtr h);',
    '  [DllImport("user32.dll")] static extern bool CloseClipboard();',
    '  [DllImport("user32.dll")] static extern IntPtr GetClipboardData(uint format);',
    '  [DllImport("gdi32.dll", CharSet = CharSet.Unicode)] static extern IntPtr CopyEnhMetaFile(IntPtr h, string file);',
    '  [DllImport("gdi32.dll")] static extern bool DeleteEnhMetaFile(IntPtr h);',
    '  public static bool Save(string file) {',
    '    if (!OpenClipboard(IntPtr.Zero)) return false;',
    '    try {',
    '      IntPtr h = GetClipboardData(14);   // CF_ENHMETAFILE',
    '      if (h == IntPtr.Zero) return false;',
    '      IntPtr copy = CopyEnhMetaFile(h, file);',
    '      if (copy == IntPtr.Zero) return false;',
    '      DeleteEnhMetaFile(copy); return true;',
    '    } finally { CloseClipboard(); }',
    '  }',
    '}',
    '"@',
    '$xl = New-Object -ComObject Excel.Application',
    '$xl.Visible = $false',
    '$xl.DisplayAlerts = $false',
    '$xl.AskToUpdateLinks = $false',
    'try {',
    '  $wb = $xl.Workbooks.Open($Workbook, 3)',
    '  # Point the chart links at this survey\'s data_fromR.xlsx and refresh',
    '  $links = $wb.LinkSources(1)',
    '  if ($links -ne $null) { foreach ($l in $links) { if ($l -ne $DataFile) { $wb.ChangeLink($l, $DataFile, 1) } } }',
    '  $xl.CalculateFull()',
    '  $i = 0',
    '  foreach ($name in $Sheets.Split("|")) {',
    '    $i++',
    '    $ws = $null',
    '    try { $ws = $wb.Worksheets.Item($name) } catch { Write-Output ("MISSING|" + $name); continue }',
    '    # One sheet failing must not stop the others: report it and go on',
    '    try {',
    '      # Area to print: last cell with content and the bottom-right of every picture/chart',
    '      $lastRow = 1; $lastCol = 1',
    '      $f = $ws.Cells.Find("*", [Type]::Missing, -4123, 2, 1, 2)',
    '      if ($f -ne $null) { $lastRow = $f.Row }',
    '      $f = $ws.Cells.Find("*", [Type]::Missing, -4123, 2, 2, 2)',
    '      if ($f -ne $null) { $lastCol = $f.Column }',
    '      # (a shape reaching into the hidden rows/columns below or right of the',
    '      # design would give the last row/column of the sheet: count only the',
    '      # visible rows and columns it covers)',
    '      foreach ($sh in $ws.Shapes) {',
    '        try {',
    '          $r = $sh.TopLeftCell.Row; $bottom = $sh.Top + $sh.Height',
    '          while ($r -lt 1048576 -and -not $ws.Rows($r + 1).Hidden -and $ws.Cells($r + 1, 1).Top -lt $bottom - 0.5) { $r++ }',
    '          $k = $sh.TopLeftCell.Column; $right = $sh.Left + $sh.Width',
    '          while ($k -lt 16384 -and -not $ws.Columns($k + 1).Hidden -and $ws.Cells(1, $k + 1).Left -lt $right - 0.5) { $k++ }',
    '          if ($r -gt $lastRow) { $lastRow = $r }',
    '          if ($k -gt $lastCol) { $lastCol = $k }',
    '        } catch {}',
    '      }',
    '      # Hidden columns/rows at the right/bottom edge add nothing',
    '      while ($lastCol -gt 1 -and $ws.Columns($lastCol).Hidden) { $lastCol-- }',
    '      while ($lastRow -gt 1 -and $ws.Rows($lastRow).Hidden) { $lastRow-- }',
    '      # Make the area A4-shaped, so the printed page has no white margins:',
    '      # add columns left and right (or rows at the bottom) in the sheet',
    '      # background colour. Only this copy in memory changes, not the file.',
    '      try {',
    '        $bg = $ws.Cells(1, 1).Interior.Color',
    '        $area = $ws.Range($ws.Cells(1, 1), $ws.Cells($lastRow, $lastCol))',
    '        $w = [double]$area.Width; $h = [double]$area.Height',
    '        $a4 = 595.28 / 841.89',
    '        if ($w / $h -lt $a4 - 0.002) {',
    '          $pad = ($h * $a4 - $w) / 2',
    '          $ws.Columns(1).Insert() | Out-Null',
    '          $lastCol = $lastCol + 1',
    '          foreach ($col in 1, ($lastCol + 1)) {',
    '            $c = $ws.Columns($col); $c.Hidden = $false; $c.ColumnWidth = 10',
    '            $c.ColumnWidth = [math]::Min(255, 10 * $pad / [double]$c.Width)',
    '            $ws.Range($ws.Cells(1, $col), $ws.Cells($lastRow, $col)).Interior.Color = $bg',
    '          }',
    '          $lastCol = $lastCol + 1',
    '        } elseif ($w / $h -gt $a4 + 0.002) {',
    '          $pad = $w / $a4 - $h',
    '          while ($pad -gt 0.5 -and $lastRow -lt 1048576) {',
    '            $r = $ws.Rows($lastRow + 1); $r.Hidden = $false',
    '            $r.RowHeight = [math]::Min(409, $pad); $pad = $pad - [double]$r.RowHeight',
    '            $lastRow = $lastRow + 1',
    '            $ws.Range($ws.Cells($lastRow, 1), $ws.Cells($lastRow, $lastCol)).Interior.Color = $bg',
    '          }',
    '        }',
    '      } catch {}',
    '      try { $ws.Visible = -1 } catch {}   # a hidden sheet cannot be printed',
    '      $ps = $ws.PageSetup',
    '      try { $ps.PrintArea = $ws.Range($ws.Cells(1, 1), $ws.Cells($lastRow, $lastCol)).Address() } catch {}',
    '      # Page layout: each setting on its own, so one the printer refuses is skipped',
    '      try { $ps.PaperSize = 9 } catch {}   # A4',
    '      try { $ps.Orientation = 1 } catch {}  # portrait',
    '      foreach ($m in "LeftMargin","RightMargin","TopMargin","BottomMargin","HeaderMargin","FooterMargin") {',
    '        try { $ps.$m = 0 } catch {}',
    '      }',
    '      foreach ($h in "LeftHeader","CenterHeader","RightHeader","LeftFooter","CenterFooter","RightFooter") {',
    '        try { $ps.$h = "" } catch {}',
    '      }',
    '      try { $ps.Zoom = $false; $ps.FitToPagesWide = 1; $ps.FitToPagesTall = 1 } catch {}',
    '      try { $ps.CenterHorizontally = $true; $ps.CenterVertically = $true } catch {}',
    '      $pdf = Join-Path $OutDir (("{0:D2}_" -f $i) + ($name -replace "[^A-Za-z0-9]+", "_") + ".pdf")',
    '      # Print to PDF; if Excel refuses, try again without the print area,',
    '      # then from a copy of the sheet in a new workbook',
    '      $err = ""',
    '      try { $ws.ExportAsFixedFormat(0, $pdf, 0, $true, $false) } catch {',
    '        $err = $_.Exception.Message',
    '        try { $ps.PrintArea = ""; $ws.ExportAsFixedFormat(0, $pdf, 0, $true, $false); $err = "" } catch {',
    '          $err = $err + " / without print area: " + $_.Exception.Message',
    '          try {',
    '            $ws.Copy(); $tmp = $xl.ActiveWorkbook',
    '            try { $tmp.Worksheets.Item(1).ExportAsFixedFormat(0, $pdf, 0, $true, $false); $err = "" } finally { $tmp.Close($false) }',
    '          } catch { $err = $err + " / from a copy: " + $_.Exception.Message }',
    '        }',
    '      }',
    '      if ($err -ne "") { throw $err }',
    '      if (-not (Test-Path $pdf)) { throw "Excel wrote no PDF" }',
    '      Write-Output ("OK|" + $name + "|" + $pdf)',
    '      # Vector copy for the Word report: Excel copies the printed area as a',
    '      # picture (EMF, as printed); a failure here only means the report',
    '      # uses a PNG picture of this page instead',
    '      try {',
    '        $emf = Join-Path $EmfDir ([System.IO.Path]::GetFileNameWithoutExtension($pdf) + ".emf")',
    '        $area = $ws.Range($ws.Cells(1, 1), $ws.Cells($lastRow, $lastCol))',
    '        $saved = $false',
    '        # first as printed, then as on screen (needs no printer)',
    '        try { $ws.Activate() } catch {}',
    '        $copyErr = ""',
    '        for ($t = 0; $t -lt 3 -and -not $saved; $t++) {',
    '          try { $area.CopyPicture($(if ($t -eq 0) { 2 } else { 1 }), -4147) | Out-Null; Start-Sleep -Milliseconds 300; $saved = [StepsEmf]::Save($emf) } catch { $copyErr = $_.Exception.Message; Start-Sleep -Milliseconds 500 }',
    '        }',
    '        if (-not $saved -and $copyErr -ne "") { throw $copyErr }',
    '        $inv = [Globalization.CultureInfo]::InvariantCulture',
    '        if ($saved) { Write-Output ("EMF|" + $name + "|" + $emf + "|" + ([double]$area.Width).ToString($inv) + "|" + ([double]$area.Height).ToString($inv)) }',
    '        else { Write-Output ("NOEMF|" + $name + "|Excel put no picture on the clipboard") }',
    '      } catch { Write-Output ("NOEMF|" + $name + "|" + ($_.Exception.Message -replace "[\\r\\n]+", " ")) }',
    '    } catch {',
    '      Write-Output ("FAILED|" + $name + "|" + ($_.Exception.Message -replace "[\\r\\n]+", " "))',
    '    }',
    '  }',
    '  $wb.Close($false)',
    '} finally {',
    '  $xl.Quit()',
    '  [System.Runtime.InteropServices.Marshal]::ReleaseComObject($xl) | Out-Null',
    '}'
  ), ps_file)

  win_path = function(p) gsub("/", "\\\\", normalizePath(p, mustWork = FALSE))
  message("Printing the infographics to A4 pages with Excel ...")
  out = suppressWarnings(system2("powershell",
    c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", shQuote(win_path(ps_file)),
      "-Workbook", shQuote(win_path(workbook)), "-DataFile", shQuote(win_path(data_file)),
      "-OutDir", shQuote(win_path(pdf_dir)), "-EmfDir", shQuote(win_path(output_dir)), "-Sheets", shQuote(paste(sheets$sheet, collapse = "|"))),
    stdout = TRUE, stderr = TRUE))
  unlink(ps_file)

  done = grep("^OK\\|", out, value = TRUE)
  if (length(done) == 0) {
    message("Infographic pages skipped: Excel could not print them.\n", paste(out, collapse = "\n"))
    return(NULL)
  }
  # One line per sheet, in workbook order, so a sheet that did not print is
  # easy to spot (also when Excel gave no answer at all for it)
  status_lines = grep("^(OK|FAILED|MISSING)\\|", out, value = TRUE)
  status_sheet = vapply(strsplit(status_lines, "|", fixed = TRUE), `[`, "", 2)
  message("Infographic sheets:")
  for (sheet_name in sheets$sheet) {
    k = match(sheet_name, status_sheet)
    if (is.na(k)) {
      message("  NO RESULT: ", sheet_name, " (Excel reported nothing for this sheet)")
      next
    }
    parts = strsplit(status_lines[k], "|", fixed = TRUE)[[1]]
    message("  ", switch(parts[1],
                         OK = paste0("printed:   ", parts[2]),
                         FAILED = paste0("FAILED:    ", parts[2], " (", parts[3], ")"),
                         MISSING = paste0("NOT FOUND: sheet '", parts[2], "' is not in the infographic workbook")))
  }
  # Anything else Excel or PowerShell said (errors, warnings)
  other = trimws(out[!grepl("^(OK|FAILED|MISSING)\\|", out) & trimws(out) != ""])
  if (length(other) > 0 && length(done) < nrow(sheets)) {
    message("Other messages from Excel/PowerShell:\n  ", paste(other, collapse = "\n  "))
  }

  parts = do.call(rbind, strsplit(done, "|", fixed = TRUE))
  pages = data.frame(sheet = parts[, 2], pdf = parts[, 3], stringsAsFactors = FALSE)
  pages = merge(sheets, pages, by = "sheet", sort = FALSE)

  # First page of each PDF as PNG that fills a whole A4 page (1654 x 2339
  # pixels at 200 dpi): cut the white border around the infographic, enlarge
  # it until it touches the page edges (no stretching), and fill what is
  # left with the infographic's own background colour

  # Each PDF page as a picture (pdftools): gives the page's background
  # colour and shape, and is the report's picture when there is no EMF
  raw_dir = file.path(tempdir(), "infographic_raw")
  dir.create(raw_dir, showWarnings = FALSE)
  pages$file = NA_character_
  pages$background = NA_character_
  pages$aspect = NA_real_

  for (r in seq_len(nrow(pages))) {
    # (pdftools' messages about fonts it has to replace are not shown)
    page = suppressMessages(suppressWarnings(pdftools::pdf_render_page(pages$pdf[r], page = 1, dpi = 300)))
    page = magick::image_read(page)
    img = magick::image_trim(page, fuzz = 4)
    background = magick::image_crop(img, "1x1+3+3")          # colour near the top-left corner
    background = as.character(magick::image_data(background, "rgb")[, 1, 1])
    background = paste0("#", paste(background, collapse = ""))
    pages$background[r] = background
    info = magick::image_info(img)
    pages$aspect[r] = info$width / info$height

    # Vector copy (EMF) made by Excel; else a full A4 picture (PNG) in temp
    emf_line = grep(paste0("^EMF\\|", pages$sheet[r], "\\|"), out, value = TRUE, fixed = FALSE)
    emf = if (length(emf_line) > 0) strsplit(emf_line[1], "|", fixed = TRUE)[[1]] else character(0)
    if (length(emf) >= 5 && file.exists(emf[3])) {
      pages$aspect[r] = as.numeric(emf[4]) / as.numeric(emf[5])
      emf = emf[3]
    } else {
      emf = ""
    }
    if (file.exists(emf)) {
      pages$file[r] = emf
    } else {
      # No EMF: a full A4 picture (PNG) instead, kept in temp
      img = magick::image_resize(img, "1654x2339")             # largest size that fits A4
      img = magick::image_extent(img, "1654x2339", gravity = "north", color = background)
      pages$file[r] = file.path(raw_dir, sub("\\.pdf$", "_page.png", basename(pages$pdf[r])))
      magick::image_write(img, pages$file[r], format = "png", density = 200)
    }
  }
  pages$png = pages$file   # older name

  n_emf = sum(grepl("\\.emf$", pages$file))
  message(n_emf, " of ", nrow(pages), " infographic pages saved as vector pictures (EMF) in ", normalizePath(output_dir))
  if (n_emf < nrow(pages)) {
    no_emf = grep("^NOEMF\\|", out, value = TRUE)
    message("  The report uses a PNG picture for the others",
            if (length(no_emf) > 0) paste0(":\n  ", paste(sub("^NOEMF\\|", "", no_emf), collapse = "\n  ")) else ".")
  }
  if (!is.null(combined_pdf)) {
    save_infographics_pdf(pages[order(match(pages$sheet, sheets$sheet)), ], combined_pdf)
  }
  pages
}

# -----------------------------------------------------------
# Function: save_infographics_pdf
# All infographic pages in one PDF, exactly as they look in the report:
# the pages are put in a Word document the same way as in the report
# (full A4, background colour to the edges, infographic on top) and Word
# saves it as PDF (vector). If Word cannot do it, Excel's own PDF pages
# are joined instead (these may have a white border).
# -----------------------------------------------------------
save_infographics_pdf = function(pages, pdf_file) {
  pages = pages[file.exists(pages$file), , drop = FALSE]
  if (nrow(pages) == 0) return(invisible(NULL))
  dir.create(dirname(pdf_file), showWarnings = FALSE, recursive = TRUE)
  unlink(pdf_file)
  ns = c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")

  # Word document with one full page per infographic
  doc = officer::read_docx()
  for (r in seq_len(nrow(pages))) {
    page = if (grepl("\\.emf$", pages$file[r], ignore.case = TRUE)) pages[r, ] else pages$file[r]
    doc = add_infographic_page(doc, page, first_in_document = TRUE)
  }
  doc = finish_infographic_pages(doc)
  # The last page's layout becomes the document's own (otherwise Word adds
  # an empty page with the default layout at the end)
  body = docx_body_xml(doc)
  sects = xml2::xml_find_all(body, "//w:p/w:pPr/w:sectPr", ns)
  last_sect = sects[[length(sects)]]
  body_sect = xml2::xml_find_first(body, "/w:document/w:body/w:sectPr", ns)
  xml2::xml_replace(body_sect, last_sect)
  xml2::xml_remove(last_sect)   # (xml_replace copies it)
  for (p in xml2::xml_find_all(body, "/w:document/w:body/w:p[not(.//w:drawing)]", ns)) xml2::xml_remove(p)
  docx_file = file.path(tempdir(), "infographics_for_pdf.docx")
  print(doc, target = docx_file)

  win_path = function(p) gsub("/", "\\\\", normalizePath(p, mustWork = FALSE))
  ps_file = tempfile(fileext = ".ps1")
  writeLines(c(
    'param([string]$Docx, [string]$Pdf)',
    '$ErrorActionPreference = "Stop"',
    '$word = New-Object -ComObject Word.Application',
    'try {',
    '  $word.Visible = $false',
    '  $word.DisplayAlerts = 0',
    '  $doc = $word.Documents.Open($Docx, $false, $true)',
    '  $doc.ExportAsFixedFormat($Pdf, 17)',
    '  $doc.Close(0)',
    '  Write-Output "PDFOK"',
    '} catch {',
    '  Write-Output ("PDFFAILED|" + ($_.Exception.Message -replace "[\\r\\n]+", " "))',
    '} finally {',
    '  $word.Quit()',
    '  [System.Runtime.InteropServices.Marshal]::ReleaseComObject($word) | Out-Null',
    '}'
  ), ps_file)
  message("Saving all infographics in one PDF with Word ...")
  out = suppressWarnings(system2("powershell",
    c("-NoProfile", "-ExecutionPolicy", "Bypass", "-File", shQuote(win_path(ps_file)),
      "-Docx", shQuote(win_path(docx_file)), "-Pdf", shQuote(win_path(pdf_file))),
    stdout = TRUE, stderr = TRUE))
  unlink(ps_file)

  if (file.exists(pdf_file)) {
    message("All ", nrow(pages), " infographic pages saved in one PDF: ", normalizePath(pdf_file))
    return(invisible(pdf_file))
  }
  message("Word could not save the infographics PDF",
          if (any(grepl("^PDFFAILED", out))) paste0(" (", sub("^PDFFAILED\\|", "", grep("^PDFFAILED", out, value = TRUE)[1]), ")") else "",
          ". Joining Excel's PDF pages instead (they may have a white border).")
  pdfs = pages$pdf[file.exists(pages$pdf)]
  if (length(pdfs) > 0 && requireNamespace("qpdf", quietly = TRUE)) {
    qpdf::pdf_combine(pdfs, output = pdf_file)
    message("All ", length(pdfs), " infographic pages saved in one PDF: ", normalizePath(pdf_file))
  }
  invisible(pdf_file)
}

# -----------------------------------------------------------
# Function: infographic_for_section
# PNG file of the infographic that belongs to a report section, or NULL
# -----------------------------------------------------------
infographic_for_section = function(section_title, pages) {
  if (is.null(pages) || nrow(pages) == 0) return(NULL)
  hit = which(sapply(pages$section_pattern, grepl, x = section_title, ignore.case = TRUE))
  if (length(hit) == 0 || !file.exists(pages$file[hit[1]])) return(NULL)
  if (grepl("\\.emf$", pages$file[hit[1]], ignore.case = TRUE)) pages[hit[1], ] else pages$file[hit[1]]
}

# -----------------------------------------------------------
# Function: add_infographic_page
# Adds an infographic as a full A4 page in its own Word section (no margins,
# empty footer). finish_infographic_pages() then tidies the section breaks.
# -----------------------------------------------------------
add_infographic_page = function(doc, png_file, first_in_document = FALSE) {
  if (!first_in_document) {
    # Section break that ends the text before: marker, replaced later by a
    # copy of the template's page layout and footers
    doc = body_add_par(doc, "@@STEPS_END_TEXT_SECTION@@", pos = "after")
  }
  if (is.data.frame(png_file)) {
    # Vector infographic (EMF): a page-size picture in the infographic's
    # background colour, with the infographic on top at full page width
    page = png_file
    bg_file = file.path(tempdir(), paste0("page_bg_", sub("#", "", page$background), ".png"))
    if (!file.exists(bg_file)) magick::image_write(magick::image_blank(16, 16, page$background), bg_file, format = "png")
    width = 8.27
    height = width / page$aspect
    if (height > 11.69) { height = 11.69; width = height * page$aspect }
    pictures = fpar(external_img(bg_file, width = 8.27, height = 11.69),
                    external_img(page$file, width = width, height = height),
                    fp_p = fp_par(padding = 0, line_spacing = 1))
  } else {
    pictures = fpar(external_img(png_file, width = 8.27, height = 11.69),
                    fp_p = fp_par(padding = 0, line_spacing = 1))
  }
  doc = body_add_fpar(doc, pictures, pos = "after")
  empty_footer = block_list(fpar(""))
  empty_header = block_list(fpar(""))
  body_end_block_section(doc, block_section(prop_section(
    page_size = page_size(orient = "portrait", width = 11906 / 1440, height = 16838 / 1440),  # A4
    page_margins = page_mar(bottom = 0, top = 0, right = 0, left = 0, header = 0, footer = 0, gutter = 0),
    type = "nextPage",
    header_default = empty_header, header_even = empty_header, header_first = empty_header,
    footer_default = empty_footer, footer_even = empty_footer, footer_first = empty_footer)))
}

# -----------------------------------------------------------
# Function: page_picture
# Turns the picture in a paragraph into one that covers the whole A4 page
# (anchored at the page corner, behind text, exact page size)
# -----------------------------------------------------------
page_picture = function(p) {
  wp = "http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing"
  inlines = xml2::xml_find_all(p, ".//*[local-name()='inline']")
  page_w = 11906 * 635                     # A4 in EMU
  page_h = 16838 * 635
  for (k in seq_along(inlines)) {
    inline = inlines[[k]]
    if (k == 1) {
      # First picture: exactly the page size, at the page corner
      for (node in xml2::xml_find_all(inline, ".//*[local-name()='extent' or local-name()='ext'][@cx]")) {
        xml2::xml_set_attr(node, "cx", as.character(page_w))
        xml2::xml_set_attr(node, "cy", as.character(page_h))
      }
      cx = page_w
      cy = page_h
    } else {
      # Further pictures (the vector infographic on its background colour):
      # own size, at the top of the page, centred across
      extent = xml2::xml_find_first(inline, "./*[local-name()='extent']")
      cx = as.numeric(xml2::xml_attr(extent, "cx"))
      cy = as.numeric(xml2::xml_attr(extent, "cy"))
    }
    anchor = xml2::read_xml(paste0(
      '<wp:anchor xmlns:wp="', wp, '" distT="0" distB="0" distL="0" distR="0" simplePos="0" ',
      'relativeHeight="', k - 1, '" behindDoc="1" locked="0" layoutInCell="1" allowOverlap="1">',
      '<wp:simplePos x="0" y="0"/>',
      '<wp:positionH relativeFrom="page"><wp:posOffset>', format(round(max(0, (page_w - cx) / 2)), scientific = FALSE),
      '</wp:posOffset></wp:positionH>',
      '<wp:positionV relativeFrom="page"><wp:posOffset>0</wp:posOffset></wp:positionV>',
      '<wp:extent cx="', format(cx, scientific = FALSE), '" cy="', format(cy, scientific = FALSE), '"/>',
      '<wp:effectExtent l="0" t="0" r="0" b="0"/><wp:wrapNone/></wp:anchor>'))
    # Keep the picture itself (name, size, image) after the wrap setting
    for (child in xml2::xml_children(inline)) {
      if (xml2::xml_name(child) %in% c("extent", "effectExtent")) next
      xml2::xml_add_child(anchor, child)
    }
    xml2::xml_replace(inline, anchor)
  }
  invisible(NULL)
}

# -----------------------------------------------------------
# Function: finish_infographic_pages
# Replaces the text-section markers with section breaks, and moves each
# infographic's section break into the picture's own paragraph so nothing
# spills onto a second page
# -----------------------------------------------------------
finish_infographic_pages = function(doc) {
  doc = fix_picture_sizes(doc)
  body = docx_body_xml(doc)
  ns = c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")

  # Infographic section breaks: paragraphs holding only a zero-margin sectPr
  page_breaks = xml2::xml_find_all(body,
    "//w:body/w:p[w:pPr/w:sectPr/w:pgMar[@w:top='0'] and not(w:r)]", ns)
  if (length(page_breaks) == 0) return(doc)

  for (m in page_breaks) {
    pic = xml2::xml_find_first(m, "preceding-sibling::w:p[1]", ns)
    sect = xml2::xml_find_first(m, "./w:pPr/w:sectPr", ns)
    ppr = xml2::xml_find_first(pic, "./w:pPr", ns)
    xml2::xml_add_child(ppr, sect)
    xml2::xml_remove(m)
    # Picture exactly the page size (A4 = 11906 x 16838 twips, 635 EMU per
    # twip), placed at the page's top-left corner behind the text, so the
    # page has no white strip whatever room Word keeps for the footer
    page_picture(pic)
  }

  # Section breaks after text: same page layout and footers as the template
  body_sect = xml2::xml_find_first(body, "/w:document/w:body/w:sectPr", ns)
  for (m in xml2::xml_find_all(body, "//w:p[w:r/w:t[text()='@@STEPS_END_TEXT_SECTION@@']]", ns)) {
    xml2::xml_remove(xml2::xml_find_all(m, "./w:r", ns))
    ppr = xml2::xml_find_first(m, "./w:pPr", ns)
    xml2::xml_add_child(ppr, body_sect)
  }

  # Text after an infographic starts on a new page (the picture sits behind
  # the text, so a continuous section would print the text over it)
  for (sect in xml2::xml_find_all(body, "//w:sectPr[not(w:pgMar[@w:top='0'])]", ns)) {
    type = xml2::xml_find_first(sect, "./w:type", ns)
    if (inherits(type, "xml_missing")) {
      pgsz = xml2::xml_find_first(sect, "./w:pgSz", ns)
      if (inherits(pgsz, "xml_missing")) xml2::xml_add_child(sect, "w:type", "w:val" = "nextPage")
      else xml2::xml_add_sibling(pgsz, "w:type", "w:val" = "nextPage", .where = "before")
    } else {
      xml2::xml_set_attr(type, "w:val", "nextPage")
    }
  }

  # An empty first paragraph (from the template) would push a first
  # infographic onto two pages: remove it
  first_p = xml2::xml_find_first(body, "/w:document/w:body/*[1]", ns)
  if (xml2::xml_name(first_p) == "p" &&
      length(xml2::xml_find_all(first_p, ".//w:r | .//w:sectPr", ns)) == 0) {
    xml2::xml_remove(first_p)
  }
  doc
}

# -----------------------------------------------------------
# Function: fix_picture_sizes
# officer writes the true picture size for Word (wp:extent) but a tiny
# size inside the picture itself (a:ext); LibreOffice uses the latter and
# shows the charts squashed. Copy the true size into both. Also make the
# picture's line height automatic (LibreOffice otherwise cuts it to one line).
# -----------------------------------------------------------
fix_picture_sizes = function(doc) {
  body = docx_body_xml(doc)
  ns = c(wp = "http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing",
         a = "http://schemas.openxmlformats.org/drawingml/2006/main")
  for (pic in xml2::xml_find_all(body, "//wp:inline", ns)) {
    extent = xml2::xml_find_first(pic, "./wp:extent", ns)
    ext = xml2::xml_find_first(pic, ".//a:xfrm/a:ext", ns)
    if (inherits(extent, "xml_missing") || inherits(ext, "xml_missing")) next
    xml2::xml_set_attr(ext, "cx", xml2::xml_attr(extent, "cx"))
    xml2::xml_set_attr(ext, "cy", xml2::xml_attr(extent, "cy"))
  }
  w_ns = c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  for (sp in xml2::xml_find_all(body, "//w:p[.//w:drawing]/w:pPr/w:spacing[@w:line]", w_ns)) {
    xml2::xml_set_attr(sp, "w:lineRule", "auto")
  }
  doc
}

# ===========================================================
# Report front matter (script 5): cover page, unnumbered headings,
# number check of the AI executive summary
# ===========================================================

# (add_cover_page and the chapter opener pages: scripts/functions/report_design.R)

# -----------------------------------------------------------
# Function: add_unnumbered_heading
# Heading 1 in the template is numbered automatically (1., 2., ...), which
# numbers the chapters. Foreword, acknowledgements, executive summary and
# the reference list are not chapters: they get the same heading style
# (so they are listed in the table of contents) with the number switched off.
# -----------------------------------------------------------
add_unnumbered_heading = function(doc, text) {
  doc = body_add_par(doc, text, style = "heading 1", pos = "after")
  ns = c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  p = docx_current_block_xml(doc)
  pstyle = xml2::xml_find_first(p, "./w:pPr/w:pStyle", ns)
  # numId 0 = no numbering for this paragraph (goes right after the style)
  xml2::xml_add_sibling(pstyle, "w:numPr", .where = "after")
  numpr = xml2::xml_find_first(p, "./w:pPr/w:numPr", ns)
  xml2::xml_add_child(numpr, "w:ilvl", "w:val" = "0")
  xml2::xml_add_child(numpr, "w:numId", "w:val" = "0")
  doc
}

# -----------------------------------------------------------
# Function: add_title_only_page
# A page with an unnumbered heading and nothing else (e.g. Foreword),
# for the team to write in Word, followed by a page break
# -----------------------------------------------------------
add_title_only_page = function(doc, title) {
  doc %>% add_unnumbered_heading(title) %>% body_add_par("", style = "JustifiedNormal") %>% body_add_break()
}

# -----------------------------------------------------------
# Function: numbers_in_text / unmatched_numbers
# Numbers quoted in a text (thousands commas removed, "12.5" kept whole),
# and the numbers in `text` that do not appear anywhere in `source_text`.
# Used to check that AI text quotes only numbers from the report itself.
# -----------------------------------------------------------
numbers_in_text = function(text) {
  text = paste(text, collapse = "\n")
  text = gsub("(?<=[0-9]),(?=[0-9]{3}\\b)", "", text, perl = TRUE)
  unique(regmatches(text, gregexpr("[0-9]+(\\.[0-9]+)?", text))[[1]])
}

unmatched_numbers = function(text, source_text) {
  setdiff(numbers_in_text(text), numbers_in_text(source_text))
}

# ===========================================================
# Text that needs a person (script 5): highlighted in yellow
# ===========================================================
# The LLM sometimes writes about itself or about missing data ("I can't
# write the narrative because only the column headers were provided"), and
# the matrix texts can hold placeholders such as "[INSERT SCALE: e.g., SECA
# 877]". Such passages are highlighted in yellow in the Word report, so the
# authors can find everything that needs their attention.

# Sentences where the LLM talks about itself, the task or missing data
attention_sentence_pattern = paste0(
  "\\bI (can't|cannot|can not|am unable|'m unable|am not able|don't have|do not have|would need|need)\\b|",
  "\\b(unable to (write|provide|generate|determine)|not (been )?provided|no (data|values|tables?|results) ",
  "(were|was|are|is) (provided|available|given)|only (the )?column headers|column headers only|",
  "(please|kindly) (provide|supply|share|send)|could you (provide|share)|",
  "insufficient (data|information) (was|were|is|are)? ?provided|the tables? (is|are|appears?) (empty|blank)|",
  "as an AI|language model)\\b")

# Placeholders in square brackets, e.g. [INSERT SCALE], [TBD], [Country]
attention_placeholder_pattern = paste0(
  "\\[[^\\]]*(insert|tbd|to be |specify|placeholder|xx|e\\.g\\.|enter |fill|add |confirm|check|",
  "unknown|missing|citation|country name|year|name of|optional|relevant statistic)[^\\]]*\\]")

# -----------------------------------------------------------
# Function: text_needs_attention
# TRUE when a text holds a placeholder or a sentence of the kind above
# -----------------------------------------------------------
text_needs_attention = function(text) {
  text = paste(text, collapse = " ")
  grepl(attention_sentence_pattern, text, ignore.case = TRUE, perl = TRUE) ||
    grepl(attention_placeholder_pattern, text, ignore.case = TRUE, perl = TRUE)
}

# -----------------------------------------------------------
# Function: add_text_paragraph
# Adds one paragraph of text in the given style. Sentences where the LLM
# talks about itself or missing data, and bracketed placeholders, are
# highlighted in yellow; highlight_all = TRUE highlights the whole paragraph
# (used for notes the authors must act on). refs: the figure and table
# numbers that exist, list(figure = ..., table = ...); mentions of them
# become live references (see reference_chunks). flag_numbers: numbers (as
# written) that the number check did not find in the R results; they are
# highlighted in green (see scripts/functions/report_number_check.R).
# Yellow = text that needs a person; green = number not confirmed by R.
# -----------------------------------------------------------
add_text_paragraph = function(doc, text, style = "JustifiedNormal", highlight_all = FALSE, refs = NULL,
                              flag_numbers = character(0)) {
  plain = fp_text_lite()
  # (officer needs a colour with shading; both are swapped for a real
  # Word highlight below, keeping the style's own text colour)
  marked = fp_text_lite(color = "#000000", shading.color = "#FFFF00")
  number_marked = fp_text_lite(color = "#000000", shading.color = "#00FF00")   # green: number not confirmed

  # Text pieces: live Figure/Table references, and numbers not found by
  # the number check in yellow
  text_chunks = function(s) {
    if (length(flag_numbers) > 0) number_chunks(s, plain, number_marked, refs, flag_numbers) else reference_chunks(s, plain, refs)
  }

  # Split into sentences, then mark whole sentences or bracketed placeholders
  chunks = list()
  # (never split inside square brackets, e.g. "[INSERT: e.g. SECA 877]")
  sentences = strsplit(trimws(text), "(?<=[.!?])\\s+(?![^\\[]*\\])", perl = TRUE)[[1]]
  for (s in seq_along(sentences)) {
    sentence = paste0(sentences[s], if (s < length(sentences)) " " else "")
    if (highlight_all || grepl(attention_sentence_pattern, sentence, ignore.case = TRUE, perl = TRUE)) {
      chunks[[length(chunks) + 1]] = ftext(sentence, marked)
      next
    }
    # Placeholders inside the sentence: highlight only the bracketed part
    hits = gregexpr(attention_placeholder_pattern, sentence, ignore.case = TRUE, perl = TRUE)[[1]]
    start = 1
    if (hits[1] > 0) {
      for (h in seq_along(hits)) {
        if (hits[h] > start) chunks = c(chunks, text_chunks(substr(sentence, start, hits[h] - 1)))
        end = hits[h] + attr(hits, "match.length")[h] - 1
        chunks[[length(chunks) + 1]] = ftext(substr(sentence, hits[h], end), marked)
        start = end + 1
      }
    }
    if (start <= nchar(sentence)) chunks = c(chunks, text_chunks(substr(sentence, start, nchar(sentence))))
  }
  if (length(chunks) == 0) chunks = list(ftext("", plain))

  doc = body_add_fpar(doc, do.call(fpar, chunks), style = style)

  # Tidy the paragraph's XML: keep only the style's paragraph settings
  # (justification, spacing, bullets), and turn the yellow and green shading
  # into Word's yellow and green highlight (removable with Word's highlighter button)
  ns = c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  p = docx_current_block_xml(doc)
  xml2::xml_remove(xml2::xml_find_all(p, "./w:pPr/*[not(self::w:pStyle)]", ns))
  for (shd in xml2::xml_find_all(p, ".//w:rPr/w:shd", ns)) {
    xml2::xml_remove(xml2::xml_find_all(shd, "../w:color", ns))
    colour = if (toupper(xml2::xml_attr(shd, "fill")) == "00FF00") "green" else "yellow"
    xml2::xml_add_sibling(shd, "w:highlight", "w:val" = colour, .where = "before")
    xml2::xml_remove(shd)
  }
  doc
}

# -----------------------------------------------------------
# Function: table_has_values
# FALSE when a results table has no rows, or no estimate in any row (the
# indicators were dropped for too few respondents, or are all missing)
# -----------------------------------------------------------
table_has_values = function(tab) {
  if (is.null(tab) || nrow(tab) == 0) return(FALSE)
  est_cols = grep("estimate", names(tab), value = TRUE)
  if (length(est_cols) == 0) return(TRUE)
  any(!is.na(as.matrix(tab[est_cols])))
}

# ===========================================================
# Results tables for the report (script 5)
# ===========================================================
# A subsection without a chart gets a table of its indicators instead,
# built here from the same numbers the LLM gets: total, by sex and by the
# first row stratifier (age group), each estimate with its 95% CI under
# it in small grey (percentages get "%", CI limits do not). Style: no vertical lines, thin rules, light green
# header, numbers right-aligned.

# -----------------------------------------------------------
# Function: results_table
# tab: the subsection's rows of rev_comp_indicator_results
# Returns a flextable, or NULL if there is nothing to show
# -----------------------------------------------------------
results_table = function(tab, col_strat = col_strat_variable[1], row_strat = row_strat_variables[1],
                         row_strat_title = row_strat_variable_titles[1],
                         header_tint = if (exists("report_tint")) report_tint else "#EAF4EE",
                         rule_colour = if (exists("report_green")) report_green else "#339966",
                         row_rule = if (exists("report_rule")) report_rule else "#D9D9D9",
                         font = if (exists("report_font")) report_font else "Segoe UI",
                         total_width = if (exists("report_text_width")) report_text_width else 6.27) {
  tab = as.data.frame(tab)
  est_col = grep("^estimate", names(tab), value = TRUE)[1]
  low_col = grep("^ci_low", names(tab), value = TRUE)[1]
  high_col = grep("^ci_high", names(tab), value = TRUE)[1]
  tab = tab[!is.na(tab[[est_col]]) & tab$stratifier %in% c("Total", col_strat, row_strat), ]
  if (nrow(tab) == 0) return(NULL)

  # Row label: the indicator's subtitle (e.g. "daily"), or its table title
  # when it has none; rows of a multi-row indicator are grouped under its title
  tab$row_label = ifelse(is.na(tab$ind_subtitle) | !nzchar(tab$ind_subtitle), tab$grp_tab_title, tab$ind_subtitle)
  tab$row_key = paste(tab$arrange_num, tab$grp_tab_title, tab$row_label, sep = "|")

  # Columns in a fixed order: Total, sex categories, age groups
  col_order = c("Total", unique(tab$category[tab$stratifier == col_strat]),
                unique(tab$category[tab$stratifier == row_strat]))
  col_order = unique(col_order)
  rows = unique(tab[, c("row_key", "arrange_num", "grp_tab_title", "row_label")])

  # Is each row a percentage? The matrix gives each indicator's type(s)
  # ("categorical;categorical", "mean", "median"), one per subtitle in order;
  # categorical = percentage
  row_is_percent = sapply(seq_len(nrow(rows)), function(r) {
    if (!exists("reporting_matrix") || !"type" %in% names(reporting_matrix)) return(TRUE)
    type = reporting_matrix$type[match(rows$arrange_num[r], reporting_matrix$arrange_num)]
    if (is.na(type)) return(TRUE)
    types = trimws(strsplit(type, ";")[[1]])
    k = match(rows$row_key[r], rows$row_key[rows$arrange_num == rows$arrange_num[r]])
    tolower(types[min(k, length(types))]) == "categorical"
  })

  # Cell text: estimate ("%" for percentages), and the CI on a second line
  fmt = function(x) formatC(x, format = "f", digits = 1)
  est = matrix("", nrow(rows), length(col_order), dimnames = list(NULL, col_order))
  ci = est
  for (r in seq_len(nrow(tab))) {
    i = match(tab$row_key[r], rows$row_key); j = match(tab$category[r], col_order)
    est[i, j] = paste0(fmt(tab[[est_col]][r]), if (row_is_percent[i]) "%" else "")
    if (!is.na(tab[[low_col]][r]) && !is.na(tab[[high_col]][r])) {
      ci[i, j] = paste0(fmt(tab[[low_col]][r]), "–", fmt(tab[[high_col]][r]))
    }
  }

  # Group header rows for indicators with several rows (e.g. Smoking status)
  group_size = table(paste(rows$arrange_num, rows$grp_tab_title))
  out_label = character(0); out_est = NULL; out_ci = NULL; is_group = logical(0)
  for (g in unique(paste(rows$arrange_num, rows$grp_tab_title))) {
    idx = which(paste(rows$arrange_num, rows$grp_tab_title) == g)
    if (length(idx) > 1) {
      out_label = c(out_label, rows$grp_tab_title[idx[1]]); is_group = c(is_group, TRUE)
      out_est = rbind(out_est, rep("", length(col_order))); out_ci = rbind(out_ci, rep("", length(col_order)))
      labels = paste0("   ", rows$row_label[idx])
    } else {
      labels = rows$grp_tab_title[idx]   # one row: the indicator's title is enough
    }
    out_label = c(out_label, labels); is_group = c(is_group, rep(FALSE, length(idx)))
    out_est = rbind(out_est, est[idx, , drop = FALSE]); out_ci = rbind(out_ci, ci[idx, , drop = FALSE])
  }

  df = data.frame(Indicator = out_label, out_est, check.names = FALSE, stringsAsFactors = FALSE)
  names(df) = c("Indicator", col_order)
  keys = c("Indicator", paste0("c", seq_along(col_order)))
  names(df) = keys

  # Title of the column stratifier: the variable name without a prefix
  # such as "Demog_" ("Demog_sex" -> "Sex")
  col_strat_title = tools::toTitleCase(gsub("_", " ", sub("^.*_", "", col_strat)))

  # Two header rows: group (Sex, Age group) over the categories; the
  # Indicator and Total columns span both rows
  col_group = c(" ", ifelse(col_order == "Total", "Total",
                     ifelse(col_order %in% tab$category[tab$stratifier == col_strat],
                            col_strat_title, row_strat_title)))
  grey = fp_text_default(color = "#777777", font.size = 7.5, font.family = font)
  ft = flextable(df) %>%
    set_header_labels(values = setNames(as.list(c("", col_order)), keys)) %>%
    add_header_row(values = col_group, top = TRUE) %>%
    merge_h(part = "header", i = 1) %>%
    merge_v(part = "header", j = 1:2) %>%
    border_remove() %>%
    font(fontname = font, part = "all") %>%
    fontsize(size = 9, part = "all") %>%
    color(color = "#333333", part = "all") %>%
    bold(part = "header") %>%
    color(i = 1, color = "#1F6B45", part = "header") %>%
    bg(bg = header_tint, part = "header") %>%
    # thin horizontal rules only: green under the header, light grey
    # between rows, dark under the last row
    hline(i = 1, j = min(3, ncol(df)):ncol(df), border = officer::fp_border(color = row_rule, width = 0.5), part = "header") %>%
    hline_bottom(border = officer::fp_border(color = rule_colour, width = 0.75), part = "header") %>%
    hline(border = officer::fp_border(color = row_rule, width = 0.5), part = "body") %>%
    hline_bottom(border = officer::fp_border(color = "#333333", width = 0.75), part = "body") %>%
    align(j = 2:ncol(df), align = "right", part = "all") %>%
    align(i = 1, align = "center", part = "header") %>%
    valign(valign = "bottom", part = "header") %>%
    align(j = 1, align = "left", part = "all") %>%
    valign(valign = "top", part = "body") %>%
    padding(padding.top = 3, padding.bottom = 3, padding.left = 4, padding.right = 4, part = "all")

  # Estimate with the CI under it, in small grey
  for (k in seq_along(col_order)) {
    key = keys[k + 1]; ci_k = out_ci[, k]
    ft = flextable::compose(ft, j = key, part = "body",
                 value = as_paragraph(as_chunk(df[[key]]),
                                      as_chunk(ifelse(nzchar(ci_k), paste0("\n", ci_k), ""), props = grey)))
  }
  if (any(is_group)) ft = bold(ft, i = which(is_group), j = 1, part = "body")
  # Fixed widths over the text width: wide label column
  label_width = 1.8
  ft %>% set_table_properties(layout = "fixed") %>%
    flextable::width(j = 1, width = label_width) %>%
    flextable::width(j = 2:ncol(df), width = (total_width - label_width) / length(col_order))
}

# ===========================================================
# Live figure and table numbers (script 5)
# ===========================================================
# Captions are Word captions ("caption" style) whose number is a SEQ field
# (SEQ Figure / SEQ Table) inside a bookmark; mentions such as "Figure 3"
# in the text are REF fields pointing at that bookmark. If a figure or
# table is added or deleted in Word, updating the fields renumbers the
# captions and every mention. The numbers R writes are kept as the
# fields' current values, so the report reads correctly before updating.

# Bookmark name of figure/table N (hidden in Word because of the "_")
ref_bookmark = function(kind, n) paste0("_Ref", if (kind == "table") "Tab" else "Fig", n)

# -----------------------------------------------------------
# Function: field_run
# A Word field (e.g. SEQ, REF) with its current value, optionally
# inside a bookmark; used as a chunk of fpar()
# -----------------------------------------------------------
field_run = function(instr, result, prop = NULL, bookmark = NULL, bookmark_id = NULL) {
  structure(list(instr = instr, result = result, prop = prop, bookmark = bookmark, bookmark_id = bookmark_id),
            class = c("steps_field", "run"))
}
registerS3method("to_wml", "steps_field", function(x, add_ns = FALSE, ...) {
  rpr = if (is.null(x$prop)) "<w:rPr/>" else officer:::rpr_wml(x$prop)
  r = function(inner) paste0("<w:r>", rpr, inner, "</w:r>")
  out = paste0(r('<w:fldChar w:fldCharType="begin"/>'),
               r(paste0('<w:instrText xml:space="preserve"> ', x$instr, ' </w:instrText>')),
               r('<w:fldChar w:fldCharType="separate"/>'),
               r(paste0('<w:t xml:space="preserve">', x$result, '</w:t>')),
               r('<w:fldChar w:fldCharType="end"/>'))
  if (!is.null(x$bookmark)) {
    out = paste0('<w:bookmarkStart w:id="', x$bookmark_id, '" w:name="', x$bookmark, '"/>', out,
                 '<w:bookmarkEnd w:id="', x$bookmark_id, '"/>')
  }
  out
}, envir = asNamespace("officer"))

# -----------------------------------------------------------
# Function: add_caption_style
# Adds Word's "caption" style (left, 9 pt bold, as in the report design) to
# a document, so captions made in Word with Insert Caption look the same
# and continue the numbering
# -----------------------------------------------------------
add_caption_style = function(doc) {
  docx_set_paragraph_style(doc, style_id = "Caption", style_name = "caption", base_on = "Normal",
                           fp_p = fp_par(text.align = "left", padding.top = 10, padding.bottom = 4,
                                         keep_with_next = TRUE),
                           fp_t = fp_text_lite(font.size = 9, bold = TRUE, color = "#333333"))
}

# -----------------------------------------------------------
# Function: add_caption
# "Figure N. Title" or "Table N. Title" as a Word caption: label and
# number bold, number a SEQ field inside the bookmark that text refers to
# -----------------------------------------------------------
add_caption = function(doc, kind, n, label, title) {
  # "Figure 3" in STEPS green, the title in the caption style (bold, dark)
  bold = fp_text_lite(bold = TRUE, color = if (exists("report_green")) report_green else "#339966")
  seq_name = if (kind == "table") "Table" else "Figure"
  doc = body_add_fpar(doc, fpar(
    ftext(paste0(label, " "), bold),
    field_run(paste0("SEQ ", seq_name, " \\* ARABIC"), n, prop = bold,
              bookmark = ref_bookmark(kind, n), bookmark_id = (if (kind == "table") 20000 else 10000) + n),
    ftext("  ", bold),
    ftext(title)), style = "caption")
  # A table's caption stays on the same page as the table under it
  if (kind == "table") {
    ppr = xml2::xml_find_first(docx_current_block_xml(doc), "./*[local-name()='pPr']")
    xml2::xml_add_child(ppr, "w:keepNext")
  }
  doc
}

# -----------------------------------------------------------
# Function: reference_chunks
# Splits plain text into text chunks and REF fields: every "Figure N",
# "Figures N and M", "Table N" (or the translated labels) whose number is
# in `refs` (list(figure = numbers, table = numbers)) gets a live number
# -----------------------------------------------------------
reference_chunks = function(text, prop, refs) {
  if (is.null(refs) || (length(refs$figure) + length(refs$table)) == 0) return(list(ftext(text, prop)))
  fig_labels = unique(c("Figures?", if (exists("translated_figure_label")) translated_figure_label))
  tab_labels = unique(c("Tables?", if (exists("translated_table_label")) translated_table_label))
  esc = function(x) gsub("([][{}()+*^$|\\\\.?])", "\\\\\\1", x)
  fig_labels = c("Figures?", esc(setdiff(fig_labels, "Figures?")))
  tab_labels = c("Tables?", esc(setdiff(tab_labels, "Tables?")))
  pattern = paste0("\\b(", paste(c(fig_labels, tab_labels), collapse = "|"), ")\\s+",
                   "\\d+(?:\\s*(?:,|and|&|to|–|-)\\s*\\d+)*")
  hits = gregexpr(pattern, text, perl = TRUE, ignore.case = TRUE)[[1]]
  if (hits[1] < 0) return(list(ftext(text, prop)))

  chunks = list(); start = 1
  add_text = function(s) if (nzchar(s)) chunks[[length(chunks) + 1]] <<- ftext(s, prop)
  for (h in seq_along(hits)) {
    m = substr(text, hits[h], hits[h] + attr(hits, "match.length")[h] - 1)
    add_text(substr(text, start, hits[h] - 1))
    kind = if (grepl(paste0("^(", paste(tab_labels, collapse = "|"), ")"), m, ignore.case = TRUE, perl = TRUE)) "table" else "figure"
    known = refs[[kind]]
    # Each number in the mention becomes a REF field if that figure/table exists
    nums = gregexpr("\\d+", m)[[1]]; pos = 1
    for (k in seq_along(nums)) {
      add_text(substr(m, pos, nums[k] - 1))
      n = as.integer(substr(m, nums[k], nums[k] + attr(nums, "match.length")[k] - 1))
      if (n %in% known) {
        chunks[[length(chunks) + 1]] = field_run(paste0("REF ", ref_bookmark(kind, n), " \\h"), n, prop = prop)
      } else {
        add_text(as.character(n))
      }
      pos = nums[k] + attr(nums, "match.length")[k]
    }
    add_text(substr(m, pos, nchar(m)))
    start = hits[h] + attr(hits, "match.length")[h]
  }
  add_text(substr(text, start, nchar(text)))
  chunks
}

# -----------------------------------------------------------
# Function: set_update_fields_on_open
# Marks a saved .docx so Word updates all fields (table of contents,
# figure and table numbers) when it is opened. officer rewrites
# settings.xml itself, so this edits the saved file.
# -----------------------------------------------------------
set_update_fields_on_open = function(docx_file) {
  tmp = tempfile("docx_"); dir.create(tmp)
  utils::unzip(docx_file, exdir = tmp)
  settings_file = file.path(tmp, "word", "settings.xml")
  settings = xml2::read_xml(settings_file)
  ns = c(w = "http://schemas.openxmlformats.org/wordprocessingml/2006/main")
  if (inherits(xml2::xml_find_first(settings, "//w:updateFields", ns), "xml_missing")) {
    # updateFields goes before these settings, if present
    after = xml2::xml_find_first(settings, paste0("/w:settings/*[self::w:hdrShapeDefaults or self::w:footnotePr or ",
      "self::w:endnotePr or self::w:compat or self::w:docVars or self::w:rsids or self::w:themeFontLang or ",
      "self::w:clrSchemeMapping or self::w:decimalSymbol or self::w:listSeparator]"), ns)
    if (inherits(after, "xml_missing")) xml2::xml_add_child(settings, "w:updateFields", "w:val" = "true")
    else xml2::xml_add_sibling(after, "w:updateFields", "w:val" = "true", .where = "before")
    xml2::write_xml(settings, settings_file)
  }
  files = list.files(tmp, recursive = TRUE, all.files = TRUE, include.dirs = FALSE)
  unlink(docx_file)
  zip::zipr(docx_file, files, include_directories = FALSE, root = tmp, mode = "mirror")
  unlink(tmp, recursive = TRUE)
  invisible(docx_file)
}
