# Table 17 accessible
#Building an accessible version.
# Note that since all Na have been replaced by 0. The NA that represent a lack of data need to be added in

full_t17 <- bind_rows(t17_reg_year, t17_reg_qtr)

t17_accessible <- full_t17 %>% transmute(Year,
                       Quarter = replace_na(Quarter, 'Annual'),
                       `Total applications made` = total_apps,
                       `Total cases started` = case_start,
                       `Total orders (including interim and variations of existing orders)` = total_ords,
                       `Total cases concluded` = case_close)