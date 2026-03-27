cop_t3_start <- 12

current_cop_year <- cop_t3_input %>%
  distinct(`Year/Quarter`) %>%
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(is.na(Quarter))

current_cop_row_seq <- seq(from = cop_t3_start, to = cop_t3_start + nrow(current_cop_year) - 1)

#List info
cop_t3_list_col <- 2
cop_t3_list_letter <- num_to_letter(cop_t1_list_col)
cop_t3_list_row_a <- 7
cop_t3_list_row_b <- 8

#####################
#Annual
#####################
cop_t3_year <- tibble(Year = current_cop_year$Year,
                      Quarter = NA_character_,
                      apps_cop = glue('SUMIFS(Table_3_source!$D:$D,Table_3_source!$A:$A,$A{current_cop_row_seq},Table_3_source!$B:$B,$B${cop_t3_list_row_b},Table_3_source!$C:$C, INDEX($O$1:$O$8,MATCH($B${cop_t3_list_row_a},$N$1:$N$8,0)))'),
                      orders_cop = glue('=SUMIFS(Table_3_source!$E:$E,Table_3_source!$A:$A,$A{current_cop_row_seq},Table_3_source!$B:$B,$B${cop_t3_list_row_b},Table_3_source!$C:$C, INDEX($O$1:$O$8,MATCH($B${cop_t3_list_row_a},$N$1:$N$8,0)))'),
                      mean_cop = glue('=SUMIFS(Table_3_source!$F:$F,Table_3_source!$A:$A,$A{current_cop_row_seq},Table_3_source!$B:$B,$B${cop_t3_list_row_b},Table_3_source!$C:$C, INDEX($O$1:$O$8,MATCH($B${cop_t3_list_row_a},$N$1:$N$8,0)))'),
                      median_cop = glue('=SUMIFS(Table_3_source!$G:$G,Table_3_source!$A:$A,$A{current_cop_row_seq},Table_3_source!$B:$B,$B${cop_t3_list_row_b},Table_3_source!$C:$C, INDEX($O$1:$O$8,MATCH($B${cop_t3_list_row_a},$N$1:$N$8,0)))'),
                      perc_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$A:$A,$A{current_cop_row_seq},Table_1_source!$B:$B,$G$9,Table_1_source!$C:$C, INDEX($O$1:$O$8,MATCH($B${cop_t3_list_row_a},$N$1:$N$8,0)))'),
                      )

cop_t3_year_final <- cop_t3_year %>% 
  mutate(across(3:ncol(.), .fns = formula_add))


#####################
#Quarterly
#####################
cop_t3_start_qtr <- cop_t3_start + length(current_cop_year)

current_cop_qtr <- cop_t3_input %>%
  distinct(`Year/Quarter`) %>%
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(!is.na(Quarter)) %>%
  arrange( Year, Quarter)

cop_qtr_row_seq <- seq(from = cop_t3_start_qtr, to = cop_t3_start_qtr + nrow(current_cop_qtr) - 1)

cop_t3_qtr <- tibble(Year = current_cop_qtr$Year,
                     Quarter = current_cop_qtr$Quarter,
                     apps_cop = glue('=SUMIFS(Table_3_source!$D:$D,Table_3_source!$A:$A,Table_3!$A{cop_qtr_row_seq} & " " & Table_3!$B{cop_qtr_row_seq},Table_3_source!$B:$B,$B${cop_t3_list_row_b},Table_3_source!$C:$C,INDEX($O$1:$O$8,MATCH($B${cop_t3_list_row_a},$N$1:$N$8,0)))'),
                     orders_cop = glue('=SUMIFS(Table_3_source!$E:$E,Table_3_source!$A:$A,Table_3!$A{cop_qtr_row_seq} & " " & Table_3!$B{cop_qtr_row_seq},Table_3_source!$B:$B,$B${cop_t3_list_row_b},Table_3_source!$C:$C,INDEX($O$1:$O$8,MATCH($B${cop_t3_list_row_a},$N$1:$N$8,0)))'),
                     mean_cop = glue('=SUMIFS(Table_3_source!$F:$F,Table_3_source!$A:$A,Table_3!$A{cop_qtr_row_seq} & " " & Table_3!$B{cop_qtr_row_seq},Table_3_source!$B:$B,$B${cop_t3_list_row_b},Table_3_source!$C:$C,INDEX($O$1:$O$8,MATCH($B${cop_t3_list_row_a},$N$1:$N$8,0)))'),
                     median_cop = glue('=SUMIFS(Table_3_source!$G:$G,Table_3_source!$A:$A,Table_3!$A{cop_qtr_row_seq} & " " & Table_3!$B{cop_qtr_row_seq},Table_3_source!$B:$B,$B${cop_t3_list_row_b},Table_3_source!$C:$C,INDEX($O$1:$O$8,MATCH($B${cop_t3_list_row_a},$N$1:$N$8,0)))'),
                     perc_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$A:$A,Table_3!$A{cop_qtr_row_seq} & " " & Table_3!$B{cop_qtr_row_seq},Table_1_source!$B:$B,$G$9,Table_1_source!$C:$C,INDEX($O$1:$O$8,MATCH($B${cop_t3_list_row_a},$N$1:$N$8,0)))')
                     )

cop_t3_qtr_final <- cop_t3_qtr %>% 
  mutate(across(3:ncol(.), .fns = formula_add))

cop_t3_qtr_final_a <- cop_t3_qtr_final %>% filter(Year == 2024) %>% mutate(across(3:ncol(.), .fns = formula_add))
cop_t3_qtr_final_b <- cop_t3_qtr_final %>% filter(Year > 2024) %>% mutate(across(3:ncol(.), .fns = formula_add))
