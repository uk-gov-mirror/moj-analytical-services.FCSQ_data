#Table 2

#####################################################
#Public Law Annual
######################################################
#Starting with Public law, the table is built column by column
child_act_pub <- child_act_csv %>% 
  filter(Public_private == 'Public law')

#Number of individual children involved in Applications
pub_ca_ind_child_year <- child_act_pub %>%
  filter(Type == 'Application', Count_type == 'Individual children') %>% 
  group_by(Year) %>% 
  summarise(pub_ind_child = sum_na(Count))

#Applications made
# pub_ca_app_made_year <- child_act_pub %>%
#   filter(Type == 'Application', Count_type == 'Application events') %>% 
#   group_by(Year) %>% 
#   summarise(pub_app_made = sum_na(Count))

#Total orders applied for (Without Child Arrangement Change)
pub_ca_ord_appl_year <- child_act_pub %>%
  filter(Type == 'Application', Count_type == 'Order type') %>% 
  group_by(Year) %>% 
  summarise(pub_ord_appl = sum_na(Count))

# Child Arrangement Combined Applications
pub_child_arr_comb_year <- child_act_pub %>%
  filter(Type == 'Application', Count_type == 'Order type', Order_type_code == 2999) %>% 
  group_by(Year) %>% 
  summarise(pub_child_arr_comb_appl = sum_na(Count))

# Child Arrangement Split Applications
pub_child_arr_split_year <- child_act_pub %>%
  filter(Type == 'Application', Count_type == 'Order type', Order_type_code %in% c(29, 30, 31, 32)) %>% 
  group_by(Year) %>% 
  summarise(pub_child_arr_split_appl = sum_na(Count))

#Joining in order to subtract the child arrangements. Pre 2021 - the combined is removed.
# Until child arrangement can be split again, it's the split that is removed from 2021 and onwards
pub_child_arr_combine_join <- pub_ca_ord_appl_year %>% 
  left_join(pub_child_arr_comb_year, by = 'Year') %>% 
  filter(Year < 2021) %>% 
  mutate(combine_col = pub_ord_appl - pub_child_arr_comb_appl) %>% 
  select(Year, combine_col)

pub_child_arr_split_join <- pub_ca_ord_appl_year %>% 
  left_join(pub_child_arr_split_year, by = 'Year') %>% 
  filter(Year >= 2021) %>% 
  mutate(pub_child_arr_split_appl = replace_na(pub_child_arr_split_appl, 0)) %>% 
  mutate(combine_col = pub_ord_appl - pub_child_arr_split_appl) %>% 
  select(Year, combine_col)

# Recombining to get final total orders applied for
pub_ca_ord_appl_year <- bind_rows(pub_child_arr_combine_join, pub_child_arr_split_join) %>%
  arrange(Year) %>% 
  rename(pub_ord_appl = combine_col)


#Cases starting
pub_ca_case_start_year <- child_act_pub %>%
  filter(Type == 'Cases', Count_type == 'Cases starting') %>% 
  group_by(Year) %>% 
  summarise(pub_case_start = sum_na(Count))

#Orders made
pub_ca_ord_made_year <- child_act_pub %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made') %>% 
  group_by(Year) %>% 
  summarise(pub_ord_made = sum_na(Count))

# Child Arrangement Combined Orders
pub_child_arr_comb_ord_year <- child_act_pub %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made', Order_type_code == 2999) %>% 
  group_by(Year) %>% 
  summarise(pub_child_arr_comb_ord_made = sum_na(Count))

# Child Arrangement Split Orders
pub_child_arr_split_ord_year <- child_act_pub %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made', Order_type_code %in% c(29, 30, 31, 32)) %>% 
  group_by(Year) %>% 
  summarise(pub_child_arr_split_ord_made = sum_na(Count))

#Joining in order to subtract the child arrangements. Pre 2021 - the combined is removed.
# Until child arrangement can be split again, it's the split that is removed from 2021 and onwards
pub_child_arr_combine_ord_join <- pub_ca_ord_made_year %>% 
  left_join(pub_child_arr_comb_ord_year, by = 'Year') %>% 
  filter(Year < 2021 | Year >= 2025) %>% 
  mutate(combine_col = pub_ord_made - pub_child_arr_comb_ord_made) %>% 
  select(Year, combine_col)

pub_child_arr_split_ord_join <- pub_ca_ord_made_year %>% 
  left_join(pub_child_arr_split_ord_year, by = 'Year') %>% 
  filter(Year >= 2021, Year < 2025) %>% 
  mutate(pub_child_arr_split_ord_made = replace_na(pub_child_arr_split_ord_made, 0)) %>% 
  mutate(combine_col = pub_ord_made - pub_child_arr_split_ord_made) %>% 
  select(Year, combine_col)

# Recombining to get final total orders made
pub_ca_ord_made_year <- bind_rows(pub_child_arr_combine_ord_join, pub_child_arr_split_ord_join) %>% 
  arrange(Year) %>% 
  rename(pub_ord_made = combine_col)

#Disposals made
# pub_ca_disp_made_year <- child_act_pub %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', !Disposal_type %in% c('Interim order', 'Interim Order')) %>% 
#   group_by(Year) %>% 
#   summarise(pub_disp_made = sum_na(Count))

# Child Arrangement Combined Disposals
# pub_child_arr_comb_disp_year <- child_act_pub %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', Order_type == 'Child arrangements, prohibited steps or specific issue') %>% 
#   group_by(Year) %>% 
#   summarise(pub_child_arr_comb_disp_made = sum_na(Count))

# Child Arrangement Split Disposals
# pub_child_arr_split_disp_year <- child_act_pub %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', 
#          Order_type %in% c('Section 8 Contact Order', 'Section 8 Residence Order', 'Section 8 Prohibited Steps Order', 'Section 8 Specific Issue Order')) %>% 
#   group_by(Year) %>% 
#   summarise(pub_child_arr_split_disp_made = sum_na(Count))
# 
# pub_child_arr_combine_disp_join <- pub_ca_disp_made_year %>% 
#   left_join(pub_child_arr_comb_disp_year, by = 'Year') %>% 
#   filter(Year < 2021 | Year >= 2025) %>% 
#   mutate(combine_col = pub_disp_made - pub_child_arr_comb_disp_made) %>% 
#   select(Year, combine_col)
# 
# pub_child_arr_split_disp_join <- pub_ca_disp_made_year %>% 
#   left_join(pub_child_arr_split_disp_year, by = 'Year') %>% 
#   filter(Year >= 2021, Year < 2025) %>% 
#   mutate(combine_col = pub_disp_made - pub_child_arr_split_disp_made) %>% 
#   select(Year, combine_col)

# Recombining to get final total orders made
# pub_ca_disp_made_year <- bind_rows(pub_child_arr_combine_disp_join, pub_child_arr_split_disp_join) %>% 
#   arrange(Year) %>% 
#   rename(pub_disp_made = combine_col)

#Cases disposed
pub_ca_case_close_year <- child_act_pub %>%
  filter(Type == 'Cases', Count_type == 'Cases closed') %>% 
  group_by(Year) %>% 
  summarise(pub_case_close = sum_na(Count))

#Gathering the public law annual tables and joining them together into one data frame
pub_annual_tables <- list(pub_ca_ind_child_year, pub_ca_ord_appl_year, pub_ca_case_start_year,
                          pub_ca_ord_made_year, pub_ca_case_close_year)

pub_join_year <- reduce(pub_annual_tables, left_join, by = 'Year')

#####################################################
#Private Law Annual
######################################################

child_act_priv <- child_act_csv %>% 
  filter(Public_private == 'Private law')

#Individual children
priv_ca_ind_child_year <- child_act_priv %>%
  filter(Type == 'Application', Count_type == 'Individual children') %>% 
  group_by(Year) %>% 
  summarise(priv_ind_child = sum_na(Count))

#Applications made
# priv_ca_app_made_year <- child_act_priv %>%
#   filter(Type == 'Application', Count_type == 'Application events') %>% 
#   group_by(Year) %>% 
#   summarise(priv_app_made = sum_na(Count))

#Total orders applied for
priv_ca_ord_appl_year <- child_act_priv %>%
  filter(Type == 'Application', Count_type == 'Order type') %>% 
  group_by(Year) %>% 
  summarise(priv_ord_appl = sum_na(Count))

# Child Arrangement Combined Applications
priv_child_arr_comb_year <- child_act_priv %>%
  filter(Type == 'Application', Count_type == 'Order type', Order_type_code == 2999) %>% 
  group_by(Year) %>% 
  summarise(priv_child_arr_comb_appl = sum_na(Count))

# Child Arrangement Split Applications
priv_child_arr_split_year <- child_act_priv %>%
  filter(Type == 'Application', Count_type == 'Order type', Order_type_code %in% c(29, 30, 31, 32)) %>% 
  group_by(Year) %>% 
  summarise(priv_child_arr_split_appl = sum_na(Count))

#Joining in order to subtract the child arrangements.
priv_child_arr_combine_join <- priv_ca_ord_appl_year %>% 
  left_join(priv_child_arr_comb_year, by = 'Year') %>% 
  mutate(combine_col = priv_ord_appl - priv_child_arr_comb_appl) %>% 
  select(Year, combine_col)

priv_child_arr_split_join <- priv_ca_ord_appl_year %>% 
  left_join(priv_child_arr_split_year, by = 'Year') %>% 
  filter(Year >= 2021) %>% 
  mutate(combine_col = priv_ord_appl - priv_child_arr_split_appl) %>% 
  select(Year, combine_col)

# Recombining to get final total orders applied for
priv_ca_ord_appl_year <- priv_child_arr_combine_join %>% 
  rename(priv_ord_appl = combine_col)


#Cases starting
priv_ca_case_start_year <- child_act_priv %>%
  filter(Type == 'Cases', Count_type == 'Cases starting') %>% 
  group_by(Year) %>% 
  summarise(priv_case_start = sum_na(Count))

#Orders made
priv_ca_ord_made_year <- child_act_priv %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made') %>% 
  group_by(Year) %>% 
  summarise(priv_ord_made = sum_na(Count))

# Child Arrangement Combined Orders
priv_child_arr_comb_ord_year <- child_act_priv %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made', Order_type_code == 2999) %>% 
  group_by(Year) %>% 
  summarise(priv_child_arr_comb_ord_made = sum_na(Count))

# Child Arrangement Split Orders
priv_child_arr_split_ord_year <- child_act_priv %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made', Order_type_code %in% c(29, 30, 31, 32)) %>% 
  group_by(Year) %>% 
  summarise(priv_child_arr_split_ord_made = sum_na(Count))

#Joining in order to subtract the child arrangements.
priv_child_arr_combine_ord_join <- priv_ca_ord_made_year %>% 
  left_join(priv_child_arr_comb_ord_year, by = 'Year') %>% 
  mutate(combine_col = priv_ord_made - priv_child_arr_comb_ord_made) %>% 
  select(Year, combine_col)

# Recombining to get final total orders made
priv_ca_ord_made_year <- priv_child_arr_combine_ord_join %>% 
  rename(priv_ord_made = combine_col)

#Disposals made
# priv_ca_disp_made_year <- child_act_priv %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', !Disposal_type %in% c('Interim order', 'Interim Order')) %>% 
#   group_by(Year) %>% 
#   summarise(priv_disp_made = sum_na(Count))

# Child Arrangement Combined Disposals
# priv_child_arr_comb_disp_year <- child_act_priv %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', Order_type == 'Child arrangements, prohibited steps or specific issue') %>% 
#   group_by(Year) %>% 
#   summarise(priv_child_arr_comb_disp_made = sum_na(Count))
# 
# # Child Arrangement Split Disposals
# priv_child_arr_split_disp_year <- child_act_priv %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', 
#          Order_type %in% c('Section 8 Contact Order', 'Section 8 Residence Order', 'Section 8 Prohibited Steps Order', 'Section 8 Specific Issue Order')) %>% 
#   group_by(Year) %>% 
#   summarise(priv_child_arr_split_disp_made = sum_na(Count))
# 
# priv_child_arr_combine_disp_join <- priv_ca_disp_made_year %>% 
#   left_join(priv_child_arr_comb_disp_year, by = 'Year') %>% 
#   mutate(combine_col = priv_disp_made - priv_child_arr_comb_disp_made) %>% 
#   select(Year, combine_col)
# 
# priv_ca_disp_made_year <- priv_child_arr_combine_disp_join %>% 
#   rename(priv_disp_made = combine_col)

#Cases disposed
priv_ca_case_close_year <- child_act_priv %>%
  filter(Type == 'Cases', Count_type == 'Cases closed') %>% 
  group_by(Year) %>% 
  summarise(priv_case_close = sum_na(Count))

#Gathering the private law annual tables and joining them together
priv_annual_tables <- list(priv_ca_ind_child_year, priv_ca_ord_appl_year, priv_ca_case_start_year,
                          priv_ca_ord_made_year, priv_ca_case_close_year)

priv_join_year <- reduce(priv_annual_tables, left_join, by = 'Year')
#################################################
#Finishing the annual part of T2
##################################################
t2_reg_year <- pub_join_year %>% left_join(priv_join_year, by = 'Year') %>% 
  filter(Year <= annual_year, !is.na(Year)) %>% 
  mutate(Qtr = NA, blank1 = NA, blank2 = NA, blank3 = NA) %>% 
  relocate(Qtr, .after = Year) %>% 
  relocate(blank1, .after = pub_case_start) %>% 
  relocate(blank2, .after = pub_case_close) %>% 
  relocate(blank3, .after = priv_case_start) %>% 
  mutate(across(where(is.numeric), ~replace_na(.x, 0)))


##Now doing the quarterly part of T2
#####################################################
#Public Law Quarterly
######################################################
#Individual children, Quarter works differently for this section so extra steps are needed
pub_ca_ind_child_qtr <- child_act_pub %>%
  filter(Type == 'Application', Count_type == 'Individual children') %>% 
  group_by(Qtr) %>% 
  summarise(pub_ind_child = sum_na(Count)) %>% 
  separate(Qtr, c('Year', 'Qtr'), sep = '-') %>% 
  mutate(Year = as.double(Year))

#Applications made
# pub_ca_app_made_qtr <- child_act_pub %>%
#   filter(Type == 'Application', Count_type == 'Application events') %>% 
#   group_by(Year, Qtr) %>% 
#   summarise(pub_app_made = sum_na(Count))

#Total orders applied for
pub_ca_ord_appl_qtr <- child_act_pub %>%
  filter(Type == 'Application', Count_type == 'Order type') %>% 
  group_by(Year, Qtr) %>% 
  summarise(pub_ord_appl = sum_na(Count))

# Child Arrangement Combined Applications
pub_child_arr_comb_qtr <- child_act_pub %>%
  filter(Type == 'Application', Count_type == 'Order type', Order_type_code == 2999) %>% 
  group_by(Year, Qtr) %>% 
  summarise(pub_child_arr_comb_appl = sum_na(Count))

# Child Arrangement Split Applications
pub_child_arr_split_qtr <- child_act_pub %>%
  filter(Type == 'Application', Count_type == 'Order type', Order_type_code %in% c(29, 30, 31, 32)) %>% 
  group_by(Year, Qtr) %>% 
  summarise(pub_child_arr_split_appl = sum_na(Count))

#Joining in order to subtract the child arrangements. Pre 2021 - the combined is removed.
# Until child arrangement can be split again, it's the split that is removed from 2021 and onwards
pub_child_arr_combine_qtr_join <- pub_ca_ord_appl_qtr %>% 
  left_join(pub_child_arr_comb_qtr, by = c('Year', 'Qtr')) %>% 
  filter(Year < 2021) %>% 
  mutate(combine_col = pub_ord_appl - pub_child_arr_comb_appl) %>% 
  select(Year, Qtr, combine_col)

pub_child_arr_split_qtr_join <- pub_ca_ord_appl_qtr %>% 
  left_join(pub_child_arr_split_qtr, by = c('Year', 'Qtr')) %>% 
  filter(Year >= 2021) %>% 
  mutate(pub_child_arr_split_appl = replace_na(pub_child_arr_split_appl, 0)) %>% 
  mutate(combine_col = pub_ord_appl - pub_child_arr_split_appl) %>% 
  select(Year, Qtr, combine_col)

# Recombining to get final total orders applied for
pub_ca_ord_appl_qtr <- bind_rows(pub_child_arr_combine_qtr_join, pub_child_arr_split_qtr_join) %>% 
  arrange(Year) %>% 
  rename(pub_ord_appl = combine_col)

#Cases starting
pub_ca_case_start_qtr <- child_act_pub %>%
  filter(Type == 'Cases', Count_type == 'Cases starting') %>% 
  group_by(Year, Qtr) %>% 
  summarise(pub_case_start = sum_na(Count))

#Orders made
pub_ca_ord_made_qtr <- child_act_pub %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made') %>% 
  group_by(Year, Qtr) %>% 
  summarise(pub_ord_made = sum_na(Count))

# Child Arrangement Combined Orders
pub_child_arr_comb_ord_qtr <- child_act_pub %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made', Order_type_code == 2999) %>% 
  group_by(Year, Qtr) %>% 
  summarise(pub_child_arr_comb_ord_made = sum_na(Count))

# Child Arrangement Split Orders
pub_child_arr_split_ord_qtr <- child_act_pub %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made', Order_type_code %in% c(29, 30, 31, 32)) %>% 
  group_by(Year, Qtr) %>% 
  summarise(pub_child_arr_split_ord_made = sum_na(Count))

#Joining in order to subtract the child arrangements. Pre 2021 - the combined is removed.
# Until child arrangement can be split again, it's the split that is removed from 2021 and onwards
pub_child_arr_combine_ord_qtr_join <- pub_ca_ord_made_qtr %>% 
  left_join(pub_child_arr_comb_ord_qtr, by = c('Year', 'Qtr')) %>% 
  filter(Year < 2021 | Year >= 2025) %>% 
  mutate(combine_col = pub_ord_made - pub_child_arr_comb_ord_made) %>% 
  select(Year, Qtr, combine_col)

pub_child_arr_split_ord_qtr_join <- pub_ca_ord_made_qtr %>% 
  left_join(pub_child_arr_split_ord_qtr, by = c('Year', 'Qtr')) %>% 
  filter(Year >= 2021, Year < 2025) %>% 
  mutate(pub_child_arr_split_ord_made = replace_na(pub_child_arr_split_ord_made, 0)) %>% 
  mutate(combine_col = pub_ord_made - pub_child_arr_split_ord_made) %>% 
  select(Year, Qtr, combine_col)

# Recombining to get final total orders made
pub_ca_ord_made_qtr <- bind_rows(pub_child_arr_combine_ord_qtr_join, pub_child_arr_split_ord_qtr_join) %>%
  arrange(Year) %>% 
  rename(pub_ord_made = combine_col)

#Disposals made
# pub_ca_disp_made_qtr <- child_act_pub %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', !Disposal_type %in% c('Interim order', 'Interim Order')) %>% 
#   group_by(Year, Qtr) %>% 
#   summarise(pub_disp_made = sum_na(Count))

# Child Arrangement Combined Disposals
# pub_child_arr_comb_disp_qtr <- child_act_pub %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', Order_type == 'Child arrangements, prohibited steps or specific issue') %>% 
#   group_by(Year, Qtr) %>% 
#   summarise(pub_child_arr_comb_disp_made = sum_na(Count))

# Child Arrangement Split Disposals
# pub_child_arr_split_disp_qtr <- child_act_pub %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', 
#          Order_type %in% c('Section 8 Contact Order', 'Section 8 Residence Order', 'Section 8 Prohibited Steps Order', 'Section 8 Specific Issue Order')) %>% 
#   group_by(Year, Qtr) %>% 
#   summarise(pub_child_arr_split_disp_made = sum_na(Count))
# 
# pub_child_arr_combine_disp_qtr_join <- pub_ca_disp_made_qtr %>% 
#   left_join(pub_child_arr_comb_disp_qtr, by = c('Year', 'Qtr')) %>% 
#   filter(Year < 2021 | Year >= 2025) %>% 
#   mutate(combine_col = pub_disp_made - pub_child_arr_comb_disp_made) %>% 
#   select(Year, Qtr, combine_col)
# 
# pub_child_arr_split_disp_qtr_join <- pub_ca_disp_made_qtr %>% 
#   left_join(pub_child_arr_split_disp_qtr, by = c('Year', 'Qtr')) %>% 
#   filter(Year >= 2021, Year < 2025) %>% 
#   mutate(combine_col = pub_disp_made - pub_child_arr_split_disp_made) %>% 
#   select(Year, Qtr, combine_col)

# Recombining to get final total orders made
# pub_ca_disp_made_qtr <- bind_rows(pub_child_arr_combine_disp_qtr_join, pub_child_arr_split_disp_qtr_join) %>% 
#   arrange(Year) %>% 
#   rename(pub_disp_made = combine_col)

#Cases disposed
pub_ca_case_close_qtr <- child_act_pub %>%
  filter(Type == 'Cases', Count_type == 'Cases closed') %>% 
  group_by(Year, Qtr) %>% 
  summarise(pub_case_close = sum_na(Count))

#Gathering the public law quarterly tables and joining them together
pub_qtr_tables <- list(pub_ca_ind_child_qtr, pub_ca_ord_appl_qtr, pub_ca_case_start_qtr,
                          pub_ca_ord_made_qtr, pub_ca_case_close_qtr)

pub_join_qtr <- reduce(pub_qtr_tables, left_join, by = c('Year', 'Qtr'))


#####################################################
#Private Law Quarterly
######################################################
#Individual children, Quarter works differently for this section
priv_ca_ind_child_qtr <- child_act_priv %>%
  filter(Type == 'Application', Count_type == 'Individual children') %>% 
  group_by(Qtr) %>% 
  summarise(priv_ind_child = sum_na(Count)) %>% 
  separate(Qtr, c('Year', 'Qtr'), sep = '-') %>% 
  mutate(Year = as.double(Year))

#Applications made
# priv_ca_app_made_qtr <- child_act_priv %>%
#   filter(Type == 'Application', Count_type == 'Application events') %>% 
#   group_by(Year, Qtr) %>% 
#   summarise(priv_app_made = sum_na(Count))

#Total orders applied for
priv_ca_ord_appl_qtr <- child_act_priv %>%
  filter(Type == 'Application', Count_type == 'Order type') %>% 
  group_by(Year, Qtr) %>% 
  summarise(priv_ord_appl = sum_na(Count))

# Child Arrangement Combined Applications
priv_child_arr_comb_qtr <- child_act_priv %>%
  filter(Type == 'Application', Count_type == 'Order type', Order_type_code == 2999) %>% 
  group_by(Year, Qtr) %>% 
  summarise(priv_child_arr_comb_appl = sum_na(Count))

# Child Arrangement Split Applications
priv_child_arr_split_qtr <- child_act_priv %>%
  filter(Type == 'Application', Count_type == 'Order type', Order_type_code %in% c(29, 30, 31, 32)) %>% 
  group_by(Year, Qtr) %>% 
  summarise(priv_child_arr_split_appl = sum_na(Count))

#Joining in order to subtract the child arrangements.
priv_child_arr_combine_qtr_join <- priv_ca_ord_appl_qtr %>% 
  left_join(priv_child_arr_comb_qtr, by = c('Year', 'Qtr')) %>% 
  mutate(combine_col = priv_ord_appl - priv_child_arr_comb_appl) %>% 
  select(Year, Qtr, combine_col)

priv_child_arr_split_join <- priv_ca_ord_appl_qtr %>% 
  left_join(priv_child_arr_split_qtr, by = c('Year', 'Qtr')) %>% 
  filter(Year >= 2021) %>% 
  mutate(combine_col = priv_ord_appl - priv_child_arr_split_appl) %>% 
  select(Year, Qtr, combine_col)

# Recombining to get final total orders applied for
priv_ca_ord_appl_qtr <- priv_child_arr_combine_qtr_join %>% 
  rename(priv_ord_appl = combine_col)

#Cases starting
priv_ca_case_start_qtr <- child_act_priv %>%
  filter(Type == 'Cases', Count_type == 'Cases starting') %>% 
  group_by(Year, Qtr) %>% 
  summarise(priv_case_start = sum_na(Count))

#Orders made
priv_ca_ord_made_qtr <- child_act_priv %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made') %>% 
  group_by(Year, Qtr) %>% 
  summarise(priv_ord_made = sum_na(Count))

# Child Arrangement Combined Orders
priv_child_arr_comb_ord_qtr <- child_act_priv %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made', Order_type_code == 2999) %>% 
  group_by(Year, Qtr) %>% 
  summarise(priv_child_arr_comb_ord_made = sum_na(Count))

# Child Arrangement Split Orders
priv_child_arr_split_ord_qtr <- child_act_priv %>%
  filter(Type == 'Disposal', Count_type == 'Order type', Disposal_type == 'Order made', Order_type_code %in% c(29, 30, 31, 32)) %>% 
  group_by(Year, Qtr) %>% 
  summarise(priv_child_arr_split_ord_made = sum_na(Count))

#Joining in order to subtract the child arrangements.
priv_child_arr_combine_ord_qtr_join <- priv_ca_ord_made_qtr %>% 
  left_join(priv_child_arr_comb_ord_qtr, by = c('Year', 'Qtr')) %>% 
  mutate(combine_col = priv_ord_made - priv_child_arr_comb_ord_made) %>% 
  select(Year, Qtr, combine_col)

# Recombining to get final total orders made
priv_ca_ord_made_qtr <- priv_child_arr_combine_ord_qtr_join %>% 
  rename(priv_ord_made = combine_col)

#Disposals made
# priv_ca_disp_made_qtr <- child_act_priv %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', !Disposal_type %in% c('Interim order', 'Interim Order')) %>% 
#   group_by(Year, Qtr) %>% 
#   summarise(priv_disp_made = sum_na(Count))
# 
# # Child Arrangement Combined Disposals
# priv_child_arr_comb_disp_qtr <- child_act_priv %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', Order_type == 'Child arrangements, prohibited steps or specific issue') %>% 
#   group_by(Year, Qtr) %>% 
#   summarise(priv_child_arr_comb_disp_made = sum_na(Count))
# 
# # Child Arrangement Split Disposals
# priv_child_arr_split_disp_qtr <- child_act_priv %>%
#   filter(Type == 'Disposal', Count_type == 'Order type', 
#          Order_type %in% c('Section 8 Contact Order', 'Section 8 Residence Order', 'Section 8 Prohibited Steps Order', 'Section 8 Specific Issue Order')) %>% 
#   group_by(Year, Qtr) %>% 
#   summarise(priv_child_arr_split_disp_made = sum_na(Count))
# 
# priv_child_arr_combine_disp_qtr_join <- priv_ca_disp_made_qtr %>% 
#   left_join(priv_child_arr_comb_disp_qtr, by = c('Year', 'Qtr')) %>% 
#   mutate(combine_col = priv_disp_made - priv_child_arr_comb_disp_made) %>% 
#   select(Year, Qtr, combine_col)
# 
# priv_ca_disp_made_qtr <- priv_child_arr_combine_disp_qtr_join %>% 
#   rename(priv_disp_made = combine_col)

#Cases disposed
priv_ca_case_close_qtr <- child_act_priv %>%
  filter(Type == 'Cases', Count_type == 'Cases closed') %>% 
  group_by(Year, Qtr) %>% 
  summarise(priv_case_close = sum_na(Count))

#Gathering the public law quarterly tables and joining them together
priv_qtr_tables <- list(priv_ca_ind_child_qtr, priv_ca_ord_appl_qtr, priv_ca_case_start_qtr,
                       priv_ca_ord_made_qtr, priv_ca_case_close_qtr)

priv_join_qtr <- reduce(priv_qtr_tables, left_join, by = c('Year', 'Qtr'))

#Finishing the quarterly part of T2
t2_reg_qtr <- pub_join_qtr %>% left_join(priv_join_qtr, by = c('Year', 'Qtr')) %>% 
  filter(!is.na(Year)) %>% 
  mutate(Qtr = paste0('Q', Qtr), blank1 = NA, blank2 = NA, blank3 = NA) %>% 
  relocate(Qtr, .after = Year) %>% 
  relocate(blank1, .after = pub_case_start) %>% 
  relocate(blank2, .after = pub_case_close) %>% 
  relocate(blank3, .after = priv_case_start) %>% 
  mutate(across(where(is.numeric), ~replace_na(.x, 0)))

# Content #########################################################################################

# time period
if(pub_quarter==4){
  
  timeperiod2 <- paste0("Annually 2011 - ", pub_year, " and quarterly Q1 2011 - Q", pub_quarter," ", pub_year)
  
} else {
  
  timeperiod2 <- paste0("Annually 2011 - ", pub_year-1, " and quarterly Q1 2011 - Q", pub_quarter," ", pub_year)
}
