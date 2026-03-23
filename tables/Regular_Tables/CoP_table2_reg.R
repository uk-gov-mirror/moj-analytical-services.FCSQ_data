# Table 2

#Yearly all data and dropping unneeded columns
t2_reg <- cop_t1_t2_input %>% 
  separate('Year/quarter', into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter('Case type' == 'All') %>%
  filter('Category' == 'All') %>%
  select(!'Case type') %>%
  select(!'Applications') %>% 
  arrange(Year)

# Content #########################################################################################

# time period
if(pub_quarter==4){
  
  timeperiod9 <- paste0("Annually 2011 - ", pub_year, " and quarterly Q1 2011 - Q", pub_quarter," ", pub_year)
  
} else {
  
  timeperiod9 <- paste0("Annually 2011 - ", pub_year-1, " and quarterly Q1 2011 - Q", pub_quarter," ", pub_year)
}