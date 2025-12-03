#Table 17

#YEAR	QUARTER	TYPE	CATEGORY	SUB_CATEGORY	POA	TOTAL
#Adding to have the correct years available

# Annually #################################################
fmpo_years <- fmpo_csv %>% distinct(Year) %>% filter(Year > 2017)

# Total Applications made
fmpo_apps_year <- fmpo_csv %>% 
  filter(Type == 'Application') %>% 
  group_by(Year) %>% 
  summarise(total_apps = sum_na(Total))

# Total cases started
fmpo_case_start_year <- fmpo_csv %>% 
  filter(Type == 'Cases started') %>% 
  group_by(Year) %>% 
  summarise(case_start = sum_na(Total))

# Total Orders made
fmpo_ords_year <- fmpo_csv %>% 
  filter(Type == 'Order made') %>% 
  group_by(Year) %>% 
  summarise(total_ords = sum_na(Total))

# Total cases stared
fmpo_case_close_year <- fmpo_csv %>% 
  filter(Type == 'Cases concluded') %>% 
  group_by(Year) %>% 
  summarise(case_close = sum_na(Total))

# Joining the columns together
fmpo_annual_tables <- list(fmpo_years,
                           fmpo_apps_year, fmpo_case_start_year,
                           fmpo_ords_year,
                            fmpo_case_close_year)

fmpo_joined_year <- reduce(fmpo_annual_tables, left_join, by = 'Year') 

#Creating the regular part of Table 17
t17_reg_year <- fmpo_joined_year %>% filter(Year <= annual_year) %>% 
  mutate(Quarter = NA, 
         blank1 = NA) %>% 
  relocate(Quarter, .after = Year) %>% 
  relocate(blank1, .after = case_start) %>% 
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))

# Quarterly #################################################
fmpo_qtrs <- fmpo_csv %>% distinct(Year, Quarter) %>% 
  filter(Year > 2017)

# Total Applications made
fmpo_apps_qtr <- fmpo_csv %>% 
  filter(Type == 'Application') %>% 
  group_by(Year, Quarter) %>% 
  summarise(total_apps = sum_na(Total))

# Total cases started
fmpo_case_start_qtr <- fmpo_csv %>% 
  filter(Type == 'Cases started') %>% 
  group_by(Year, Quarter) %>% 
  summarise(case_start = sum_na(Total))


# Total Orders made
fmpo_ords_qtr <- fmpo_csv %>% 
  filter(Type == 'Order made') %>% 
  group_by(Year, Quarter) %>% 
  summarise(total_ords = sum_na(Total))

# Total cases stared
fmpo_case_close_qtr <- fmpo_csv %>% 
  filter(Type == 'Cases concluded') %>% 
  group_by(Year, Quarter) %>% 
  summarise(case_close = sum_na(Total))

# Joining the columns together
fmpo_qtr_tables <- list(fmpo_qtrs,
                          fmpo_apps_qtr, fmpo_case_start_qtr,
                           fmpo_ords_qtr,
                          fmpo_case_close_qtr)

fmpo_joined_qtr <- reduce(fmpo_qtr_tables, left_join, by = c('Year', 'Quarter'))

#Creating the regular part of Table 17. 
# NAs are replaced with 0 but this will be overwritten later where na remains a genuine lack of data rather than 0
t17_reg_qtr <- fmpo_joined_qtr %>% 
  mutate(Quarter = paste0('Q', Quarter), 
         blank1 = NA) %>% 
  relocate(Quarter, .after = Year) %>% 
  relocate(blank1, .after = case_start) %>% 
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))

# time period
if(pub_quarter==4){
  
  timeperiod17 <- paste0("Annually 2018 - ", pub_year, " and quarterly Q1 2018 - Q", pub_quarter," ", pub_year)
  
} else {
  
  timeperiod17 <- paste0("Annually 2018 - ", pub_year-1, " and quarterly Q1 2018 - Q", pub_quarter," ", pub_year)
}