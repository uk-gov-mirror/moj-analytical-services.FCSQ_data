# Table 4

#The table is built column by column from CSV file

# 16 - 18 
cop_16_18 <- cop_t4_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Ageband` == "16-18 yrs") %>%
  select( -`Ageband`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# 19 - 21
cop_19_21 <- cop_t4_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Ageband` == "19-21 yrs") %>%
  select( -`Ageband`) %>% 
  arrange(desc(is.na(Quarter)), Year, Quarter)

# 16 - 21
cop_16_21 <- cop_t4_input %>% 
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(`Ageband` %in% c("16-18 yrs", "19-21 yrs")) %>%
  group_by(Year, Quarter) %>%
  summarise(Count = sum(Count, na.rm = TRUE), .groups = "drop") %>%
  arrange(desc(is.na(Quarter)), Year, Quarter)


cop_t4_final <- cop_16_18 %>%
  full_join(cop_19_21, by = c("Year", "Quarter")) %>%
  full_join(cop_16_21, by = c("Year", "Quarter")) %>%
  arrange(desc(is.na(Quarter)), Year, Quarter)


cop_t4_year_final <- cop_t4_final %>% filter(is.na(Quarter))
cop_t4_qtr_final_a <- cop_t4_final %>% filter(Year == 2024, !is.na(Quarter))
cop_t4_qtr_final_b <- cop_t4_final %>% filter(Year > 2024, !is.na(Quarter))