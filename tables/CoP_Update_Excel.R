

# Import ##########################################################################################

# template Excel sheet
options(digits = 15) # Set the number of significant figure to 15 (same as excel)

# Turn off summarise warnings
options(dplyr.summarise.inform = FALSE)

# Downloads the template from the s3 bucket. This will be filled in with data
Rs3tools::download_file_from_s3(paste0(csv_folder, "CoP Annex template", " ", pub_year, " Q", pub_quarter, ".xlsx"), "tables/CoP Annex Template.xlsx", overwrite = TRUE)
cop_template <- openxlsx::loadWorkbook(file=paste0(path_to_project, "CoP Annex Template.xlsx"))


# Editing #########################################################################################
# data is used for source data where needed for tables with drop downs
# table is used for the table itself

# Fills in time periods for the index page
source(paste0(path_to_project, "CoP_index.R"))

# loads the footnotes for each table
source(paste0(path_to_project, "CoP_footnotes.R"))

#Formula tables. Formulas are added in the sheet as well using write formula.

#Table 1

####################################################################
# Loading the data source
source(paste0(path_to_project, "Regular_Tables/CoP_table1_reg.R"))
openxlsx::writeData(wb = cop_template,
                    sheet = 'Table_1',
                    x = coptimeperiod,
                    startRow = 3,
                    colNames = F)

# Adjusting row height for notes.
cop_t1_note_heights <- rep(14.3, length(cop_notes1))

# Writing the data and notes into the template
write_formatted_table(workbook = cop_template, 
                      sheet_name = 'Table_1', 
                      tables = list(cop_t1_year_final, cop_t1_qtr_final_a, cop_t1_qtr_final_b), 
                      notes = cop_notes1, 
                      starting_row = cop_t1_start, 
                      quarterly_format = c(2,3),
                      note_row_heights = cop_t1_note_heights)

####################################################################

#Table 3

####################################################################
source(paste0(path_to_project, "Regular_Tables/CoP_table3_reg.R"))
openxlsx::writeData(wb = cop_template,
                    sheet = 'Table_3',
                    x = coptimeperiod,
                    startRow = 3,
                    colNames = F)

# Adjusting row height for notes.
cop_t3_note_heights <- rep(14.3, length(cop_notes3))


cop_t3_note_adjust <- note_adjuster(notes = c(2,3,4), table = 3)
cop_t3_note_heights[cop_t3_note_adjust] = c(25,35,25)

# Writing the data and notes into the template
write_formatted_table(workbook = cop_template, 
                      sheet_name = 'Table_3', 
                      tables = list(cop_t3_year_final, cop_t3_qtr_final_a, cop_t3_qtr_final_b), 
                      notes = cop_notes3, 
                      starting_row = cop_t3_start, 
                      quarterly_format = c(2,3),
                      note_row_heights = cop_t3_note_heights)


####################################################################

# Now data frames for the non formula tables are added into the excel workbook.
# Any not applicable and suppressed values are also added here.
# tables
#None Formula Tables - These tables don't contain formulas so the scripts just create the data frames containing the data
####################################################################

#Table 2

####################################################################
# Loading the data source
source(paste0(path_to_project, "Regular_Tables/CoP_table2_reg.R"))

# Writing the time period
openxlsx::writeData(wb = cop_template,
                    sheet = 'Table_2',
                    x = coptimeperiod,
                    startRow = 3,
                    colNames = F)

# the start row of the data
cop_t2_start <- 6

# Adjusting row height for notes.
cop_t2_note_heights <- rep(14.3, length(cop_notes2))

# Writing the data and notes into the template
write_formatted_table(workbook = cop_template, 
                      sheet_name = 'Table_2', 
                      tables = list(cop_t2_year_final,cop_t2_qtr_final_a,cop_t2_qtr_final_b), 
                      notes = cop_notes2, 
                      starting_row = cop_t2_start, 
                      quarterly_format = c(2,3),
                      note_row_heights = cop_t2_note_heights)

############################################################################

#Table 4

############################################################################
# Loading the data source
source(paste0(path_to_project, "Regular_Tables/CoP_table4_reg.R"))

# Writing the time period
openxlsx::writeData(wb = cop_template,
                    sheet = 'Table_4',
                    x = coptimeperiod,
                    startRow = 3,
                    colNames = F)

# the start row of the data
cop_t4_start <- 7

# Adjusting row height for notes.
cop_t4_note_heights <- rep(14.3, length(cop_notes4))


cop_t4_note_adjust <- note_adjuster(notes = c(1), table = 4)
cop_t4_note_heights[cop_t4_note_adjust] = c(25)

# Writing the data and notes into the template
write_formatted_table(workbook = cop_template, 
                      sheet_name = 'Table_4', 
                      tables = list(cop_t4_year_final,cop_t4_qtr_final_a,cop_t4_qtr_final_b), 
                      notes = cop_notes4, 
                      starting_row = cop_t4_start, 
                      quarterly_format = c(2,3),
                      note_row_heights = cop_t4_note_heights)

############################################################################
# Extra parts added for formula tables

# Adding sources for formula tables
source(paste0(path_to_project, "Regular_Tables/CoP_table_sources.R"))


# Export ##########################################################################################
openxlsx::saveWorkbook(cop_template, paste0(path_to_project, glue("Court of Protection Tables ({pub_months_short} {pub_year}).xlsx")), overwrite = TRUE)
#openxlsx::saveWorkbook(template, paste0(path_to_project,"test_output_2022_q1.xlsx"), overwrite = TRUE)
