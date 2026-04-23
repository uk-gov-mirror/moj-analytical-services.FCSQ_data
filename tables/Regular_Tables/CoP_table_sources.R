# NAs are stripped when read in R so need to be put back afterwards
# Adding source for Table 1

cop_table_1_lookup <- cop_t1_t2_input %>% mutate(across(where(is.numeric), ~replace_na(.x, 0)))
openxlsx::writeData(wb = cop_template,
                    sheet = 'Table_1_source',
                    x = cop_table_1_lookup)

# Adding source for Table 3

cop_table_3_lookup <- cop_t3_input %>% mutate(across(where(is.numeric), ~replace_na(.x, 0)))
openxlsx::writeData(wb = cop_template,
                    sheet = 'Table_3_source',
                    x = cop_table_3_lookup)