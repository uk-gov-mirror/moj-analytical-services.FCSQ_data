# Accessible Tables 


# A cover page, with subheaded sections of information
# cover_df <- tribble(
#   ~"Subsection title", ~"Subsection body",
#   "Description", "Statistics on the types and volume of cases that have passed through the Family Court in an accessible format",
#   "Data issues to note", "Please refer to the 'Data Quality issues' section of the accompanying bulletin for further details",
#   "Format", "A set of tables, all in an accessible format. Each tab contains only one table each. The data for what is Tables 3 and 4 in the regular tables contains two separate counts so are split into Tables 3a, 3b, 4a and 4b respectively",
#   "Publication dates", glue("This data was originally published at 9:30am on {pub_date}. The next publication will be published at 9:30 am on {next_pub_date}."),
#   "Contact details", "Carly Gray\nHead of Access to Justice Data and Statistics\nPhone Number: 0778 427 5495",
#   "Statistical Contact Email", ""
# )

cover_df <- list(
  "Description" = c("Statistics on the types and volume of cases that have passed through the Family Court in an accessible format"),
  "Data issues to note" = c("Please refer to the 'Data Quality issues' section of the accompanying bulletin for further details"),
  "Notes about these tables" = c("- Figures in these tables may differ from those published previously, as the data are sourced from live administrative systems. Minor revisions may appear in earlier years, while more recent quarters are more likely to show larger changes.",
                                 
                                 "- A series of CSV files are published alongside these tables. For detailed information about their contents, please refer to the *'Family Court CSV'* zip file, which includes a guide and the accompanying datasets. This file can be downloaded from the publication page."),
  "Format" = c("A set of tables, all in an accessible format. Each tab contains only one table each. The data for what is Tables 3 and 4 in the regular tables contains two separate counts so are split into Tables 3a, 3b, 4a and 4b respectively"),
  "Publication dates" = c(glue("This data was originally published at 9:30am on {pub_date}. The next publication will be published at 9:30 am on {next_pub_date}.")),
  "Contact details" = c("Rita Kumi-Ampofo\nHead of Access to Justice Data and Statistics\nPhone Number: 07890 398 384 "),
  "Statistical Contact Email" = "")
  

table_sources_access <- c("HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan",
             "HMCTS One Performance Truth (OPT) system",
             "HMCTS One Performance Truth (OPT) system",
             "HMCTS FamilyMan and Core Case Data",
             "HMCTS FamilyMan and Core Case Data",
             "Court of Protection data management system",
             "Court of Protection data management system",
             "HMCTS FamilyMan",
             "Office of the Public Guardian data management systems SIRIUS and Casrec",
             "HMCTS ProbateMan system to Q1 2019, HMCTS Core Case Data from Q2 2019, HMCTS Pentaho system (contested cases only)",
             "HMCTS Core Case Data",
             "HMCTS Core Case Data")

# A contents page, with the sheet names and titles
contents_df <- tribble(
  ~"Sheet name", ~"Sheet title",
  "Notes", "Notes",
  "Table_1", "Cases starting and cases concluding in Family courts in England and Wales",
  "Table_2", "Public and Private (Children Act) cases started and disposed, counted by case, individual children, applications and disposals, in England and Wales",
  "Table_2b", "Open caseload for public law cases by age of case, England and Wales",
  "Table_3a", "Number of orders applied for in Public and Private law (Children Act) applications made in the Family courts in England and Wales, by type of order",
  "Table_3b", "Number of children involved in Public and Private law (Children Act) applications made in the Family courts in England and Wales, by type of order",
  "Table_4a", "Number of orders in Public and Private law (Children Act) made in Family courts in England and Wales, by type of order",
  "Table_4b", "Number of children involved in Public and Private law (Children Act) orders made in Family courts in England and Wales, by type of order",
  "Table_5", "Number of individual children involved in Public and Private (Children Act) applications made in the Family courts in England and Wales by age",
  "Table_6", "Number of individual parties involved in Public and Private (Children Act) cases in England and Wales",
  "Table_7", "Number of Public and Private (Children Act) cases started in England and Wales by High court indicator and area",
  "Table_8", "Summary statistics on the time to first definitive disposal for care proceedings in the Family courts of England and Wales",
  "Table_9", "Summary statistics on the timeliness of Private law cases from issue to final order in the Family courts of England and Wales",
  "Table_10", "Number of disposals and average time to first definitive disposal in courts in England and Wales by case type and legal representaion of parties",
  "Table_10b", "Number of disposals and average time to first definitive disposal in courts in England and Wales by new divorce case type and legal representaion of parties",
  "Table_11", "Legal representation status of applicants and respondents in cases with at least one hearing in Family courts in England and Wales",
  "Table_12", "Number of cases relating to matrimonial proceedings (including civil partnerships), with selected average times, in England and Wales",
  "Table_12b", "Number of cases relating to matrimonial proceedings (including civil partnerships), for New Divorce Law, in England and Wales",
  "Table_13", "Progression of divorce cases (including civil partnerships) started for England and Wales",
  "Table_14", "Number of applications and disposals made for one or more types of financial remedy (formerly ancillary relief) orders, in England and Wales",
  "Table_15", "Applications and orders made for domestic violence remedies in England and Wales",
  "Table_16", "Applications and disposals of Forced Marriage Protection Orders made in the High Court and county courts, England and Wales",
  "Table_17", "Applications and disposals of Female Genital Mutilation Protection Orders, England and Wales",
  "Table_18", "Applications for adoption and related orders made in courts in England and Wales",
  "Table_19", "Orders issued for adoption and related orders in courts in England and Wales",
  "Table_20", "Court of Protection Applications made in England and Wales",
  "Table_21", "Court of Protection Orders made in England and Wales",
  "Table_22", "Number of deprivation of liberty applications made in the High Court in England and Wales by age of child",
  "Table_23", "Office of the Public Guardian applications registered in England and Wales",
  "Table_24", "Number of applications made and grants issued for grants of representation in probate proceedings, by type and method of application, and grant revocations, standings searches and contested probate cases",
  "Table_25", "Average time to grant issue for grants of representation in probate proceedings, England and Wales",
  "Table_26", "Probate - Open caseload in the Probate Service by type and age of case, England and Wales"
  
)


# Adding Sources. timeperiod from index page
timeperiods_all <- c(timeperiod1, timeperiod2, timeperiod2b, timeperiod3, timeperiod3, timeperiod4, timeperiod4,
                     timeperiod5, timeperiod6, timeperiod7, timeperiod8, timeperiod9, timeperiod10, timeperiod10b,
                     timeperiod11, timeperiod12, timeperiod12b, timeperiod13, timeperiod15, timeperiod16,
                     timeperiod17, timeperiod18, timeperiod19, timeperiod20, timeperiod21, timeperiod22, timeperiod22a, timeperiod23, timeperiod24, timeperiod25, timeperiod26)

contents_df <- contents_df %>% mutate(Source = c(NA, table_sources_access),
                                      `Time period` = c(NA, timeperiods_all))

# Number of tables in the accessible worksheet
data_table_tabs <- contents_df$`Sheet name`
table_num_access <- length(data_table_tabs) - 1

# Adding time periods and notes to titles of the data
space_tab_names <- contents_df$`Sheet name`[2:(table_num_access + 1)] %>% str_replace('_', ' ')

table_titles <- contents_df$`Sheet title`[2:(table_num_access + 1)]

table_titles <- paste0(space_tab_names, ': ', table_titles, ', ', timeperiods_all, ' ',  title_notes)

# A notes page, notes_all is made from the update excel file
notes_df2 <- tribble(
  ~"Table number", ~"Note number", ~"Note text",
  "All Tables","[c]", "Suppress values (confidential).",
 "All Tables", "[r]", "Revision.",
 "All Tables", "[x]", "Not available.",
 "All Tables", "[z]", "Not applicable.")


notes_df <- bind_rows(notes_df2, notes_all)

custom_rows = list(
  NA_character_,
  NA_character_,
  NA_character_,
  "Data Quality Notice: Forced marriage/FGM protection order data: The data source for these tables (Table 1, 16 and 17) is incomplete and so please use the data with caution. Please refer to the 'Data Quality issues' section of the accompanying bulletin for further details.",
  "Data Quality Notice: Public law data: Data quality checks carried out during migration from FamilyMan to CCD has revealed an error in the order volumes in the old system, these have now been corrected therefore some orders may have lower volumes compared to those in previous publications. Please treat figures from earlier in the series with caution.",
  NA_character_,
  NA_character_,
  NA_character_,
  "Data Quality Notice: Public law data: Data quality checks carried out during migration from FamilyMan to CCD has revealed an error in the order volumes in the old system, these have now been corrected therefore some orders may have lower volumes compared to those in previous publications. Please treat figures from earlier in the series with caution.",
  "Data Quality Notice: Public law data: Data quality checks carried out during migration from FamilyMan to CCD has revealed an error in the order volumes in the old system, these have now been corrected therefore some orders may have lower volumes compared to those in previous publications. Please treat figures from earlier in the series with caution.",
  NA_character_,
  NA_character_,
  "Data Quality Notice: Public law data issues: Data quality checks carried out during migration from FamilyMan to CCD have shown that some cases in FamilyMan were mistakenly being entered as high court cases. This has now been corrected in CCD therefore the number of high court cases may be lower compared to the previously reported volumes. Please treat older figures with caution.",
  NA_character_,
  NA_character_,
  "Data Quality Notice: Financial remedy data: Timeliness data is currently not available in Table 10. Please refer to the 'Data Quality issues' section of the accompanying bulletin for further details.",
  NA_character_,
  "Data Quality Notice: Divorce data: Hearing data is not available from Q2 2022 in Tables 11 and 13 when the new law was introduced. Please refer to the 'Data Quality issues' section of the accompanying bulletin for further details.",
  "Notice: Please note that the Divorce, Dissolution and Separation Act 2020 introduced a minimum period of 20 weeks between the start of proceedings and application for conditional order, which will impact all timeliness measures.",
  "Notice: Please note that the Divorce, Dissolution and Separation Act 2020 introduced a minimum period of 20 weeks between the start of proceedings and application for conditional order, which will impact all timeliness measures.",
  "Data Quality Notice: Divorce data: Hearing data is not available from Q2 2022 in Tables 11 and 13 when the new law was introduced. Please refer to the 'Data Quality issues' section of the accompanying bulletin for further details.",
  NA_character_,
  NA_character_,
  NA_character_,
  NA_character_,
  NA_character_,
  NA_character_,
  "Notice: Court of Protection data: Following the transition to a new data system in July 2024,it is not recommended that comparisons to data prior to this time be made due to improved recording practices and several changes to the categorisations published.",
  "Notice: Court of Protection data: Following the transition to a new data system in July 2024,it is not recommended that comparisons to data prior to this time be made due to improved recording practices and several changes to the categorisations published.",
  NA_character_,
  NA_character_,
  NA_character_,
  NA_character_
  )

fcsq_a11y <- create_a11ytable(
  tab_titles = c("Cover", "Contents", data_table_tabs),
  sheet_types = c("cover", "contents", "notes", rep("tables", table_num_access)),
  sheet_titles = c(
    paste0("Family Court Statistics Quarterly Tables",", ", pub_months, " ", pub_year),
    "Table of contents",
    "Notes",
    table_titles),
  sources = c(
    NA_character_,
    NA_character_,
    NA_character_,
    table_sources_access
    
  ),
  blank_cells = rep(NA_character_, table_num_access + 3),
  custom_rows = custom_rows,
  tables = list(
    cover_df,
    contents_df,
    notes_df,
    t1_accessible,
    t2_accessible,
    t2b_accessible,
    t3a_accessible,
    t3b_accessible,
    t4a_accessible,
    t4b_accessible,
    t5_accessible,
    t6_accessible,
    t7_accessible,
    t8_accessible,
    t9_accessible,
    t10_accessible,
    t10b_accessible,
    t11_accessible,
    t12_accessible,
    t12b_accessible,
    t13_accessible,
    t15_accessible,
    t16_accessible,
    t17_accessible,
    t18_accessible,
    t19_accessible,
    t20_accessible,
    t21_accessible,
    t22_accessible,
    t22a_accessible,
    t23_accessible,
    t24_accessible,
    t25_accessible,
    t26_accessible
    
  )
)

fcsq_wb <- generate_workbook(fcsq_a11y)
saveWorkbook(fcsq_wb, "fcsq_accessible.xlsx", overwrite = TRUE)
