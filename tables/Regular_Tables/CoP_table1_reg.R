# Table 1 regular

#Keeping track of row to start with
cop_t1_start <- 9

current_cop_year <- cop_t1_t2_input %>%
  distinct(`Year/Quarter`) %>%
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(is.na(Quarter))

current_cop_row_seq <- seq(from = cop_t1_start, to = cop_t1_start + nrow(current_cop_year) - 1)

#List info
cop_t1_list_col <- 2
cop_t1_list_letter <- num_to_letter(cop_t1_list_col)
cop_t1_list_row <- 6

#####################
#Annual
#####################
cop_t1_year <- tibble(Year = current_cop_year$Year,
                      Quarter = NA_character_,
                      all_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!C$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      pna_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!D$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      one_pna_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!E$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      pw_cop =glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!F$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      one_pw_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!G$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      trustee_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!H$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      epa_lpa_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!I$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      epa_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!J$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      lpa_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!K$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      exist_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!L$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      dis_cop =glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!M$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      dol_cop =glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!N$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      oth_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!O$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      int_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!P$7,Table_1_source!$A:$A, Table_1!$A{current_cop_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      )
                         
cop_t1_year_final <- cop_t1_year %>% 
  mutate(across(3:ncol(.), .fns = formula_add))

#####################
#Quarterly
#####################
cop_t1_start_qtr <- cop_t1_start + length(current_cop_year)

current_cop_qtr <- cop_t1_t2_input %>%
  distinct(`Year/Quarter`) %>%
  separate(`Year/Quarter`, into = c("Year", "Quarter"), sep = " ", convert = TRUE) %>%
  filter(!is.na(Quarter)) %>%
  arrange( Year, Quarter)

cop_qtr_row_seq <- seq(from = cop_t1_start_qtr, to = cop_t1_start_qtr + nrow(current_cop_qtr) - 1)

cop_t1_qtr <- tibble(Year = current_cop_qtr$Year,
                      Quarter = current_cop_qtr$Quarter,
                      all_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!C$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      pna_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!D$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      one_pna_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!E$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      pw_cop =glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!F$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      one_pw_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!G$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      trustee_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!H$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      epa_lpa_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!I$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      epa_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!J$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      lpa_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!K$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      exist_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!L$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      dis_cop =glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!M$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      dol_cop =glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!N$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      oth_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!O$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
                      int_cop = glue('=SUMIFS(Table_1_source!$D:$D,Table_1_source!$C:$C, Table_1!P$7,Table_1_source!$A:$A, Table_1!$A{cop_qtr_row_seq} & " " & Table_1!$B{cop_qtr_row_seq},Table_1_source!$B:$B, Table_1!${cop_t1_list_letter}${cop_t1_list_row})'),
)

cop_t1_qtr_final <- cop_t1_qtr %>% 
  mutate(across(3:ncol(.), .fns = formula_add))

cop_t1_qtr_final_a <- cop_t1_qtr_final %>% filter(Year == 2024) %>% mutate(across(3:ncol(.), .fns = formula_add))
cop_t1_qtr_final_b <- cop_t1_qtr_final %>% filter(Year > 2024) %>% mutate(across(3:ncol(.), .fns = formula_add))



# time period
if(pub_quarter==4){
  
  coptimeperiod <- paste0("Annually 2024 - ", pub_year, " and quarterly Q3 2024 - Q", pub_quarter," ", pub_year)
  
} else {
  
  coptimeperiod <- paste0("Annually 2024 - ", pub_year-1, " and quarterly Q3 2024 - Q", pub_quarter," ", pub_year)
}