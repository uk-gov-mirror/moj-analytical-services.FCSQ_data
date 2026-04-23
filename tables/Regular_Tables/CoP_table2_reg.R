# Table 2

#The table is built column by column from CSV file

# all orders and dropping unneeded columns
cop_all_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "All") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# property and affairs
cop_pa_deputy_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "Property and Affairs Deputy") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# one off property and affairs
cop_1pa_deputy_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "One off Property and Affairs") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# Personal Welfare Deputy (Health and Welfare Deputy)
cop_hw_deputy_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "Personal Welfare Deputy (Health and Welfare Deputy)") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# One off Personal Welfare (Health and Welfare)
cop_1hw_deputy_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "One off Personal Welfare (Health and Welfare)") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# New Trustee
cop_trustee_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "New Trustee") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# Will Gift and Settlement
cop_gift_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "Will Gift and Settlement") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# Enduring Power of Attorney (EPA)
cop_epa_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "Enduring Power of Attorney (EPA)") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# Lasting Power of Attorney (LPA)
cop_lpa_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "Lasting Power of Attorney (LPA)") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# Orders by existing Deputy or registered Attorney
cop_existing_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "Applications/Orders by existing Deputy or registered Attorney") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# Discharge Deputy
cop_discharge_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "Discharge Deputy") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# Deprivation of Liberty
cop_dol_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "Deprivation of Liberty") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# Other
cop_other_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "Other") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# Interim
cop_interim_orders <- cop_t1_t2_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Case Type` == "All", `Category` == "Interim") %>%
  select(-`Case Type`, -`Category`, -`Applications`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

cop_t2_final <- cop_all_orders %>%
  full_join(cop_pa_deputy_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_1pa_deputy_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_hw_deputy_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_1hw_deputy_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_trustee_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_gift_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_epa_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_lpa_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_existing_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_discharge_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_dol_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_other_orders, by = c("Year", "Quarter")) %>%
  full_join(cop_interim_orders, by = c("Year", "Quarter")) %>%
  arrange(desc(is.na(Quarter)), Year, Quarter)

cop_t2_year_final <- cop_t2_final %>% filter(is.na(Quarter))
cop_t2_qtr_final_a <- cop_t2_final %>% filter(Year == 2024, !is.na(Quarter))
cop_t2_qtr_final_b <- cop_t2_final %>% filter(Year > 2024, !is.na(Quarter))