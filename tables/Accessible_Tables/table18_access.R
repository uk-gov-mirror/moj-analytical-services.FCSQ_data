# Table 18 accessible
#Building an accessible version.
# Note that since all Na have been replaced by 0. The NA that represent a lack of data need to be added in

full_t18 <- bind_rows(t18_reg_year, t18_reg_qtr)

t18_accessible <- full_t18 %>% transmute(Year,
                                         Quarter = replace_na(Quarter, 'Annual'),
                                         `Total applications made` = total_apps,
                                         `Total cases started` = case_start,
                                         `Total orders (including interim and variations of existing orders)` = total_ords,
                                         `Total cases concluded` = case_close)

