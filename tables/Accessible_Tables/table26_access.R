# Table 26 accessible

full_t26 <- probate_open_caseload_csv
  
t26_accessible_a <- full_t26 %>%
                  transmute(
                    Year,
                    Quarter,
                    `Applicant Type` = Applicant_type,
                    `Digital or Paper` = Digital_paper_channel,
                    `Total Open Caseload` = Total_open_caseload,
                    `Caseload type: Cases that are stopped, or new cases where HMCTS is waiting for documentation` = Total_non_workable_open_caseload,
                    `Caseload type: The remaining caseload, which is workable`=Total_workable_open_caseload,
                    `Grant type: Grant of Probate`=Total_open_caseload_probate,
                    `Grant type: Grant of Administration with Will annexed`=Total_open_caseload_admin_will,
                    `Grant type: Grant of Administration`= Total_open_caseload_admin,
                    `Age of open case: up to but not including 6 months old` = Open_caseload_up_to_6m,
                    `Age of open case: 6 months up to but not including 12 months old`= Open_caseload_6m_to_12m,
                    `Age of open case: 12 months up to but not including 24 months old`= Open_caseload_12m_to_24m,
                    `Age of open case: 24 months and older`= Open_caseload_over_24m,
                    ) 

t26_accessible_year <- t26_accessible_a %>% filter(Quarter == '')
t26_accessible_qtr <-  t26_accessible_a %>% filter(Quarter != '')

t26_accessible <- bind_rows(t26_accessible_year, t26_accessible_qtr) %>% 
  arrange(`Digital or Paper`, `Applicant Type`) %>% 
  mutate(`Digital or Paper` = str_replace(`Digital or Paper`, 'All', 'Digital and Paper'),
         `Applicant Type` = str_replace(`Applicant Type`, 'All', 'Personal and Solicitor')) %>% 
  mutate(Quarter = if_else(Quarter == '', 'Annual', Quarter))
  
  
  
  
  
  
  
  
  
  
  
