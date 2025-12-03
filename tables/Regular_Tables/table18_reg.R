#Table 18

#YEAR	QUARTER	TYPE	CATEGORY	SUB_CATEGORYTOTAL
#Adding to have the correct years available

# Annually #################################################
fgm_years <- fgm_csv %>% distinct(Year) %>% filter(Year > 2017)

# Total Applications made
fgm_apps_year <- fgm_csv %>% 
  filter(Type == 'Application') %>% 
  group_by(Year) %>% 
  summarise(total_apps = sum_na(Total))

# Total cases started
fgm_case_start_year <- fgm_csv %>% 
  filter(Type == 'Cases started') %>% 
  group_by(Year) %>% 
  summarise(case_start = sum_na(Total))

# Total Orders made
fgm_ords_year <- fgm_csv %>% 
  filter(Type == 'Order made') %>% 
  group_by(Year) %>% 
  summarise(total_ords = sum_na(Total))

# Total cases concluded
fgm_case_close_year <- fgm_csv %>% 
  filter(Type == 'Cases concluded') %>% 
  group_by(Year) %>% 
  summarise(case_close = sum_na(Total))

# Joining the columns together
fgm_annual_tables <- list(fgm_years,
                           fgm_apps_year, fgm_case_start_year,
                           fgm_ords_year,
                           fgm_case_close_year)

fgm_joined_year <- reduce(fgm_annual_tables, left_join, by = 'Year') 

#Creating the regular part of Table 18
t18_reg_year <- fgm_joined_year %>% filter(Year <= annual_year) %>% 
  mutate(Quarter = NA, 
         blank1 = NA) %>% 
  relocate(Quarter, .after = Year) %>% 
  relocate(blank1, .after = case_start) %>% 
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))

# Quarterly #################################################
fgm_qtrs <- fgm_csv %>% distinct(Year, Quarter) %>% 
  filter(Year > 2017)

# Total Applications made
fgm_apps_qtr <- fgm_csv %>% 
  filter(Type == 'Application') %>% 
  group_by(Year, Quarter) %>% 
  summarise(total_apps = sum_na(Total))

# Total cases started
fgm_case_start_qtr <- fgm_csv %>% 
  filter(Type == 'Cases started') %>% 
  group_by(Year, Quarter) %>% 
  summarise(case_start = sum_na(Total))


# Total Orders made
fgm_ords_qtr <- fgm_csv %>% 
  filter(Type == 'Order made') %>% 
  group_by(Year, Quarter) %>% 
  summarise(total_ords = sum_na(Total))

# Total cases concluded
fgm_case_close_qtr <- fgm_csv %>% 
  filter(Type == 'Cases concluded') %>% 
  group_by(Year, Quarter) %>% 
  summarise(case_close = sum_na(Total))

# Joining the columns together
fgm_qtr_tables <- list(fgm_qtrs,
                        fgm_apps_qtr, fgm_case_start_qtr,
                        fgm_ords_qtr,
                        fgm_case_close_qtr)

fgm_joined_qtr <- reduce(fgm_qtr_tables, left_join, by = c('Year', 'Quarter'))

#Creating the regular part of Table 18. 
# NAs are replaced with 0 but this will be overwritten later where na remains a genuine lack of data rather than 0
t18_reg_qtr <- fgm_joined_qtr %>% 
  mutate(Quarter = paste0('Q', Quarter), 
         blank1 = NA) %>% 
  relocate(Quarter, .after = Year) %>% 
  relocate(blank1, .after = case_start) %>% 
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))


# time period
if(pub_quarter==4){
  
  timeperiod18 <- paste0("Annually 2018 - ", pub_year, " and quarterly Q1 2018 - Q", pub_quarter," ", pub_year)
  
} else {
  
  timeperiod18 <- paste0("Annually 2018 - ", pub_year-1, " and quarterly Q1 2018 - Q", pub_quarter," ", pub_year)
}