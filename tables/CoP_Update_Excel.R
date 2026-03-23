

# Import ##########################################################################################

# template Excel sheet
options(digits = 15) # Set the number of significant figure to 15 (same as excel)

# Turn off summarise warnings
options(dplyr.summarise.inform = FALSE)

# Downloads the template from the s3 bucket. This will be filled in with data
Rs3tools::download_file_from_s3(paste0(csv_folder, "CoP Annex template", " ", pub_year, " Q", pub_quarter, ".xlsx"), "tables/CoP Annex Template.xlsx", overwrite = TRUE)
template <- openxlsx::loadWorkbook(file=paste0(path_to_project, "CoP Annex Template.xlsx"))

#template <- openxlsx::loadWorkbook(file=paste0(path_to_project, "My template.xlsx"))

# Editing #########################################################################################
# data is used for source data where needed for tables with drop downs
# table is used for the table itself

# Fills in time periods for the index page
source(paste0(path_to_project, "CoP_index.R"))

# loads the footnotes for each table
source(paste0(path_to_project, "footnotes.R"))

#Formula tables. Formulas are added in the sheet as well using write formula.


# Now data frames for the non formula tables are added into the excel workbook.
# Any not applicable and suppressed values are also added here.
# tables
#None Formula Tables - These tables don't contain formulas so the scripts just create the data frames containing the data
####################################################################
#Summary Tables
#Table 1

####################################################################
# Loading the data source
source(paste0(path_to_project, "Regular_Tables/table1_reg.R"))

# Writing the time period
openxlsx::writeData(wb = template,
                    sheet = 'Table_1',
                    x = timeperiod1,
                    startRow = 3,
                    colNames = F)

# the start row of the data
t1_start <- 9

# Adjusting row height for notes.
t1_note_heights <- rep(14.3, length(notes1))



t1_note_adjust <- note_adjuster(notes = c(1), table = 1)
t1_note_heights[t1_note_adjust] = c(25)

# Writing the data and notes into the template
write_formatted_table(workbook = template, 
                      sheet_name = 'Table_1', 
                      tables = list(t1_reg_year, t1_reg_qtr), 
                      notes = notes1, 
                      starting_row = t1_start, 
                      quarterly_format = c(2),
                      note_row_heights = t1_note_heights)

############################################################################
# Extra parts added for formula tables

# Adding sources for formula tables
source(paste0(path_to_project, "Regular_Tables/table_sources.R"))

# dropdowns used for formulas are added here
source(paste0(path_to_project, "Regular_Tables/lists.R"))

# Export ##########################################################################################
openxlsx::saveWorkbook(template, paste0(path_to_project, glue("Family Court Tables ({pub_months_short} {pub_year}).xlsx")), overwrite = TRUE)
#openxlsx::saveWorkbook(template, paste0(path_to_project,"test_output_2022_q1.xlsx"), overwrite = TRUE)
