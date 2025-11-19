# Table 26 accessible

full_t26 <- probate_open_caseload_csv
  
t26_accessible <- full_t26 %>%
                  transmute(
                    Year,
                    Quarter = replace_na(Quarter, 'Annual'),
                    `Applicant Type` = applicant_type,
                    `Digital or Paper` = digital_paper_channel,
                    `Total Open Caseload` = total_open_caseload,
                    `Caseload type: Cases that are stopped, or new cases where HMCTS is waiting for documentation` = total_non_workable_open_caseload,
                    `Caseload type: The remaining caseload, which is workable`=total_workable_open_caseload,
                    `Grant type: Grant of Probate`=total_open_caseload_probate,
                    `Grant type: Grant of Administration with Will annexed`=total_open_caseload_admin_will,
                    `Grant type: Grant of Administration`= total_open_caseload_admin,
                    `Age of open case: up to but not including 6 months old` = open_caseload_up_to_6m,
                    `Age of open case: 6 months up to but not including 12 months old`= open_caseload_6m_to_12m,
                    `Age of open case: 12 months up to but not including 24 months old`= open_caseload_12m_to_24m,
                    `Age of open case: 24 months and older`= open_caseload_over_24m,
                    )
  
  
  
  
  
  
  
  
  
  
  
  
  
