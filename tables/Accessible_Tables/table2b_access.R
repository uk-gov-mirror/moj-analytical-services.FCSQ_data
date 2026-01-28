#Table 2b Accessible

full_t2b <- bind_rows(t2b_reg_year, t2b_reg_qtr)

t2b_accessible <- full_t2b %>% 
  transmute(Year,
            Quarter = replace_na(Quarter, 'Annual'),
            `Total open caseload` = Total_open_caseload,
            `Number of open cases by waiting time: up to 26 weeks` = Open_caseload_up_to_26w,
            `Number of open cases by waiting time: more than 26 weeks to 52 weeks` = Open_caseload_26w_to_52w,
            `Number of open cases by waiting time: more than 52 weeks to 90 weeks` = Open_caseload_52w_to_90w,
            `Number of open cases by waiting time: more than 90 weeks and older` = Open_caseload_over_90w
  )
