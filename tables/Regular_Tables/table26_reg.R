# Table 26

#Creating a lookup column with no spaces

probate_open_caseload_lookup <- probate_open_caseload_csv %>% 
                                mutate(Lookup = case_when(is.na(Quarter) ~ paste0(Digital_paper_channel, Year, Applicant_type),
                                  TRUE ~ paste0(Digital_paper_channel, Year, Quarter, Applicant_type))) %>% 
                                relocate(Lookup)

# Selecting the distinct Years and Quarters needed to be present in the table, and combining them into a single list (and counting items in this new list)

probate_open_caseload_period_years <- probate_open_caseload_lookup %>% 
                                      distinct(Year) %>% 
                                      mutate(Quarter = NA) %>% 
                                      filter(Year <= annual_year) %>% 
                                      arrange(Year)

probate_open_caseload_period_quarter <- probate_open_caseload_lookup %>% 
                                        distinct(Year, Quarter) %>% 
                                        filter(Year <= annual_year,!Quarter=="") %>% 
                                        arrange(Year, Quarter)


probate_open_caseload_period <- bind_rows(probate_open_caseload_period_years, probate_open_caseload_period_quarter)

probate_open_caseload_period_rowcount <- nrow(probate_open_caseload_period)

#Setting the location of the first cell to be populated in the template

t26_start <- 12
start_col <- 3

#Setting the location of where the lists are located in the template 

t26_list_col <- 2
t26_list_letter <- num_to_letter(t26_list_col)
t26_list_a_row <- 7
t26_list_b_row <- 8

#Setting up the other parameters used in the process

#Empty columns in the template

probate_open_caseload_blank_cols <- c(4,7,11)

#Start and end columns in the template

probate_open_caseload_columns_all <- seq(from = 3, to = 15)

#List of columns to be populated as part of the process

probate_open_caseload_columns <- setdiff(probate_open_caseload_columns_all, probate_open_caseload_blank_cols)

#List of rows to be populated as part of the process

probate_open_caseload_rows <- seq(probate_open_caseload_period_rowcount) + t26_start - 1


#Defining the structure of the table - including the vlookup formulae used to get the values

full_t26 <- tibble(Year = probate_open_caseload_period$Year,
                   Quarter = probate_open_caseload_period$Quarter,
                   total_open_caseload = glue('=VLOOKUP(${t26_list_letter}${t26_list_b_row}&${t26_list_letter}${t26_list_a_row}&$A{probate_open_caseload_rows}&$B{probate_open_caseload_rows},\'Table 26 source\'!$A:$O,6,FALSE)'),
                   blank1 = NA,
                   cases_halted = glue('=VLOOKUP(${t26_list_letter}${t26_list_b_row}&${t26_list_letter}${t26_list_a_row}&$A{probate_open_caseload_rows}&$B{probate_open_caseload_rows},\'Table 26 source\'!$A:$O,7,FALSE)'),
                   cases_progressing = glue('=VLOOKUP(${t26_list_letter}${t26_list_b_row}&${t26_list_letter}${t26_list_a_row}&$A{probate_open_caseload_rows}&$B{probate_open_caseload_rows},\'Table 26 source\'!$A:$O,8,FALSE)'),
                   blank2 = NA,
                   type_probate = glue('=VLOOKUP(${t26_list_letter}${t26_list_b_row}&${t26_list_letter}${t26_list_a_row}&$A{probate_open_caseload_rows}&$B{probate_open_caseload_rows},\'Table 26 source\'!$A:$O,9,FALSE)'),
                   type_admin_with_will = glue('=VLOOKUP(${t26_list_letter}${t26_list_b_row}&${t26_list_letter}${t26_list_a_row}&$A{probate_open_caseload_rows}&$B{probate_open_caseload_rows},\'Table 26 source\'!$A:$O,10,FALSE)'),
                   type_admin = glue('=VLOOKUP(${t26_list_letter}${t26_list_b_row}&${t26_list_letter}${t26_list_a_row}&$A{probate_open_caseload_rows}&$B{probate_open_caseload_rows},\'Table 26 source\'!$A:$O,11,FALSE)'),
                   blank3 = NA,
                   age_0to6 = glue('=VLOOKUP(${t26_list_letter}${t26_list_b_row}&${t26_list_letter}${t26_list_a_row}&$A{probate_open_caseload_rows}&$B{probate_open_caseload_rows},\'Table 26 source\'!$A:$O,12,FALSE)'),
                   age_6to12 = glue('=VLOOKUP(${t26_list_letter}${t26_list_b_row}&${t26_list_letter}${t26_list_a_row}&$A{probate_open_caseload_rows}&$B{probate_open_caseload_rows},\'Table 26 source\'!$A:$O,13,FALSE)'),
                   age_12to24 = glue('=VLOOKUP(${t26_list_letter}${t26_list_b_row}&${t26_list_letter}${t26_list_a_row}&$A{probate_open_caseload_rows}&$B{probate_open_caseload_rows},\'Table 26 source\'!$A:$O,14,FALSE)'),
                   age_24plus = glue('=VLOOKUP(${t26_list_letter}${t26_list_b_row}&${t26_list_letter}${t26_list_a_row}&$A{probate_open_caseload_rows}&$B{probate_open_caseload_rows},\'Table 26 source\'!$A:$O,15,FALSE)'),
                    )


# Splitting into year and quarter for formating purposes. Marking as formula columns

t26_reg_year <- full_t26 %>% filter(is.na(Quarter)) %>% mutate(across(.cols = 3:ncol(.), .fns = formula_add))

t25_reg_qtr_a <- full_t25 %>% filter(Year == 2019, !is.na(Quarter)) %>% mutate(across(.cols = 3:ncol(.), .fns = formula_add))
t25_reg_qtr_b <- full_t25 %>% filter(Year != 2019, !is.na(Quarter)) %>% mutate(across(.cols = 3:ncol(.), .fns = formula_add))

# Marking columns as formula

# time period
if(pub_quarter==4){
  
  timeperiod25 <- paste0("Annually 2020 - ", pub_year, " and quarterly Q2 2019 - Q", pub_quarter," ", pub_year)
  
} else {
  
  timeperiod25 <- paste0("Annually 2020 - ", pub_year-1, " and quarterly Q2 2019 - Q", pub_quarter," ", pub_year)
}
