#Table 2b

#####################################################
#Public Law Caseload Annual
######################################################

#Total open caseload
pub_total_caseload_year <- pub_open_caseload_csv %>%
  filter(is.na(Quarter), Region == 'England and Wales') %>% 
  select(Year, Total_open_caseload)

#Open Caseload to 26 weeks
pub_caseload_under_26_year <- pub_open_caseload_csv %>%
  filter(is.na(Quarter), Region == 'England and Wales') %>% 
  select(Year, Open_caseload_up_to_26w)

#Open Caseload 26 to 52 weeks
pub_caseload_26_to_52_year <- pub_open_caseload_csv %>%
  filter(is.na(Quarter), Region == 'England and Wales') %>% 
  select(Year, Open_caseload_26w_to_52w)

#Open Caseload 52 to 90 weeks
pub_caseload_52_to_90_year <- pub_open_caseload_csv %>%
  filter(is.na(Quarter), Region == 'England and Wales') %>% 
  select(Year, Open_caseload_52w_to_90w)

#Open Caseload over 90 weeks
pub_caseload_over_90_year <- pub_open_caseload_csv %>%
  filter(is.na(Quarter), Region == 'England and Wales') %>% 
  select(Year, Open_caseload_over_90w)


#Gathering the public law annual tables and joining them together into one data frame
pub_caseload_annual_tables <- list(pub_total_caseload_year, pub_caseload_under_26_year, pub_caseload_26_to_52_year,
                          pub_caseload_52_to_90_year, pub_caseload_over_90_year)

pub_caseload_join_year <- reduce(pub_caseload_annual_tables, left_join, by = 'Year')

t2b_reg_year <- pub_caseload_join_year %>% 
  arrange(Year) %>% 
  filter(Year <= annual_year, !is.na(Year)) %>% 
  mutate(Quarter = NA) %>% 
  relocate(Quarter, .after = Year) %>% 
  mutate(across(where(is.numeric), ~replace_na(.x, 0)))

#####################################################
#Public Law Caseload Quarterly
######################################################

#Total open caseload
pub_total_caseload_qtr <- pub_open_caseload_csv %>%
  filter(!is.na(Quarter), Region == 'England and Wales') %>% 
  select(Year, Quarter, Total_open_caseload)

#Open Caseload to 26 weeks
pub_caseload_under_26_qtr <- pub_open_caseload_csv %>%
  filter(!is.na(Quarter), Region == 'England and Wales') %>% 
  select(Year, Quarter, Open_caseload_up_to_26w)

#Open Caseload 26 to 52 weeks
pub_caseload_26_to_52_qtr <- pub_open_caseload_csv %>%
  filter(!is.na(Quarter), Region == 'England and Wales') %>% 
  select(Year, Quarter, Open_caseload_26w_to_52w)

#Open Caseload 52 to 90 weeks
pub_caseload_52_to_90_qtr <- pub_open_caseload_csv %>%
  filter(!is.na(Quarter), Region == 'England and Wales') %>% 
  select(Year, Quarter, Open_caseload_52w_to_90w)

#Open Caseload over 90 weeks
pub_caseload_over_90_qtr <- pub_open_caseload_csv %>%
  filter(!is.na(Quarter), Region == 'England and Wales') %>% 
  select(Year, Quarter, Open_caseload_over_90w)


#Gathering the public law annual tables and joining them together into one data frame
pub_caseload_qtr_tables <- list(pub_total_caseload_qtr, pub_caseload_under_26_qtr, pub_caseload_26_to_52_qtr,
                                   pub_caseload_52_to_90_qtr, pub_caseload_over_90_qtr)

pub_caseload_join_qtr <- reduce(pub_caseload_qtr_tables, left_join, by = c('Year', 'Quarter'))

t2b_reg_qtr <- pub_caseload_join_qtr %>% 
  arrange(Year, Quarter) %>% 
  mutate(Quarter = paste0('Q', Quarter)) %>% 
  mutate(across(where(is.numeric), ~replace_na(.x, 0)))

# Content #########################################################################################

# time period
if(pub_quarter==4){
  
  timeperiod2b <- paste0("Annually 2011 - ", pub_year, " and quarterly Q1 2011 - Q", pub_quarter," ", pub_year)
  
} else {
  
  timeperiod2b <- paste0("Annually 2011 - ", pub_year-1, " and quarterly Q1 2011 - Q", pub_quarter," ", pub_year)
}
