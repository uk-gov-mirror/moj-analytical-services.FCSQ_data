# This file contains the model and spreadsheet generation. It takes the source code for Domestic Violence 
# and then fits and evaluates several different models to it.
# File should be uploaded to the forecast folder

# Load in source files
source(paste0(path_to_forecast,'settings.R'))
source(paste0(path_to_forecast,'fpp3_functions.R'))

# Load in some libraries
library(ggplot2)
library(tsibble)
library(fpp3)

# Set openxlsx options
options("openxlsx.dateFormat" = "dd/mm/yyyy")
opxls_terminal_style <- openxlsx::createStyle(fontName = 'Courier New', fontSize = 9)

#Setting some variables
c_fc_upto_period <- tsibble::yearmonth(lubridate::dmy("01-07-2025"))
path_to_forecast <- '~/FCSQ_data/forecast/'

#Reading my dataset and making it to tsibble
dv_complete_data <- readr::read_csv(paste0(path_to_forecast, "dv_complete_data.csv")) %>% dplyr::rename_with(stringr::str_to_title)

dv_complete_ts <- dv_complete_data %>% dplyr::mutate(Month_text = make_yearmonth(Year, Month)) %>% 
  fable::as_tsibble(index = Month_text, key = c(Variable, Region))

#Renaming dataset to match the name used in Time Series
ts_fpp3 <- dv_complete_ts %>% select(!c(Year, Quarter, Month))

# Save the keys in vector
group_keys_vec <- tsibble::key_vars(dv_complete_ts)

# Check tsibble structure and contents
print(key_data(dv_complete_ts))


#Establishing model definition
# Loading spreadsheet that contains the model specifications
model_def <- openxlsx::read.xlsx(paste0(path_to_forecast, "model_def.xlsx"), sheet = 1) %>% as_tibble()

model_def <- model_def %>% 
  select(-case_type_name_group)

# Parse model definition and group them into lists
model_def_expr <- model_def %>% 
  # dplyr::filter(is_cmbn_model == FALSE) %>% 
  dplyr::rowwise() %>% 
  dplyr::mutate(model_expr = rlang::list2("{model_name}" := rlang::parse_expr(model_def)) %>% list()) %>% 
  dplyr::group_by(across(-c(model_name, model_def, model_expr))) %>% 
  dplyr::summarise(model_expr = list(unlist(model_expr)), .groups="drop") %>% 
  dplyr::ungroup()

### Model definition for all case types

# Default base models
model_def_all_ctype_single <- model_def_expr %>% 
  dplyr::filter(MonitorID == 0 & is_cmbn_model == FALSE) %>% 
  dplyr::select(model_expr) %>% 
  dplyr::rename(model_all_ctype_single = model_expr) %>% 
  unlist(recursive = FALSE)

# Default combination models
model_def_all_ctype_cmbn <- model_def_expr %>% 
  dplyr::filter(MonitorID == 0 & is_cmbn_model == TRUE) %>% 
  dplyr::select(model_expr) %>% 
  dplyr::select(model_all_ctype_cmbn = model_expr) %>% 
  unlist(recursive = FALSE)

# Nesting models for each particular type of data
ts_tsibble <- ts_fpp3 %>% 
  dplyr::group_by(across(dplyr::all_of(group_keys_vec))) %>% 
  # tidyr::nest() %>% 
  dplyr::group_nest(keep = TRUE) %>% 
  dplyr::ungroup() %>% 
  dplyr::rowwise() %>%
  # Add keys variables as tibble
  dplyr::mutate(grp_df = list(across(dplyr::all_of(group_keys_vec)))) %>% 
  dplyr::ungroup() 

# Adding list of models
ts_tibble_01 <- ts_tsibble %>% dplyr::mutate(model_single = model_def_all_ctype_single, model_cmbn = model_def_all_ctype_cmbn)

#Applying a filter to the data
ts_tibble_02_filter <- ts_tibble_01 %>% 
  dplyr::mutate(data_to_fit = purrr::map(data, ~tsibble::filter_index(., ~ "2024-06")))

#Applying models and forecasts
ts_tibble_03_model_fit <- ts_tibble_02_filter %>% dplyr::mutate(ts_models_pre = purrr::map2(data_to_fit, model_single, apply_models)) %>% 
  # Apply combination models
  dplyr::mutate(ts_models = purrr::map2(ts_models_pre, model_cmbn, apply_combination_models))

ts_tibble_04_fcsts <- ts_tibble_03_model_fit %>% 
  # Get the latest date in the time series
  dplyr::mutate(data_earliest_date = purrr::reduce(purrr::map(data_to_fit, ~min(.[[tsibble::index_var(.)]])), c),
                data_latest_date = purrr::reduce(purrr::map(data_to_fit, ~max(.[[tsibble::index_var(.)]])), c)) %>%
  # Calculate number of forecast periods. If c_fc_to_period is not a date then assign c_fc_to_period. Otherwise calculate different between dates.
  dplyr::mutate(num_forecast_periods = 
                  ifelse(is_date_type(c_fc_upto_period),
                         purrr::map(data_latest_date, ~c_fc_upto_period - .),
                         c_fc_upto_period)) %>% 
  # Apply forecasts
  dplyr::mutate(forecasts = purrr::map2(ts_models, num_forecast_periods, ~fabletools::forecast(.x, h = .y)))

##### Cross validation #####

if (c_eval_model == TRUE) {
  ts_tibble_05_cv_train <- ts_tibble_04_fcsts %>% 
    dplyr::mutate(eval_fcst_h = ifelse(is.null(c_eval_num_periods), num_forecast_periods, c_eval_num_periods)) %>% 
    dplyr::mutate(ts_training = purrr::map2(data_to_fit, eval_fcst_h, ~trim_tsibble(.x, trim_end=.y)))
  
  ts_tibble_06_cv_eval <- ts_tibble_05_cv_train %>% 
    dplyr::mutate(ts_eval = purrr::pmap(.l = list(ts_train = ts_training,
                                                  ts_original = data_to_fit,
                                                  model_list = model_single,
                                                  model_object = ts_models,
                                                  model_comb = model_cmbn,
                                                  h = eval_fcst_h),
                                        .f = ts_evaluation,
                                        refit = c_eval_refit,
                                        eval_type = c_eval_type, 
                                        cv_split = c_eval_cv_split)
    ) %>% 
    tidyr::unnest_wider(ts_eval, simplify = FALSE)
  
}

#Checking Data Frame
# ts_tibble_06_cv_eval %>% filter(Variable == 'Total orders applied for') %>% pull(acc_summary)
# ts_tibble_06_cv_eval %>% filter(Variable == 'Total orders applied for') %>% pull(acc_report)
# ts_tibble_06_cv_eval %>% filter(Variable == 'Total orders applied for') %>% pull(acc_model_fcst)
# ts_tibble_06_cv_eval %>% filter(Variable == 'Total orders applied for') %>% pull(ts_models)
# 
# forecast_frame <- ts_tibble_06_cv_eval %>% filter(Variable == 'Total orders applied for') %>% 
#   pull(forecasts) %>% purrr::pluck(1) %>% filter(.model == 'hw_damp_09') 
# 
# 
# total_ords_apps <- dv_complete_ts %>% filter(Variable == 'Total orders applied for')
# 
# forecast_frame %>% autoplot(total_ords_apps)
# forecast_frame %>% mutate(Quarter = yearquarter(Month_text)) %>% as_tibble() %>% group_by(Quarter) %>% summarise(Agg = sum(.mean)) %>% ungroup()
# 
# dv_order_applied_for <- dv_complete_ts %>% filter(Variable == 'Total orders applied for')
# first_table <- ts_tibble_04_fcsts %>% filter(Variable == 'Total orders applied for') %>% pull(forecasts) %>% purrr::pluck(1)
# 
# #STL decomposition
# ts_tibble_04_fcsts %>% filter(Variable == 'Total orders applied for') %>% pull(data_to_fit) %>% purrr::pluck(1) %>% 
#   model(stl = STL(Count)) %>% components() %>% autoplot()
# 
# first_table %>% filter(.model == 'combo1') 
# 
# first_table %>% autoplot(dv_order_applied_for)
# 
# #Test
# first_group <- first_table %>% as_tibble() %>%  group_by(.model) %>% 
#   summarise(Quart_Count = sum(.mean, na.rm = TRUE)) %>% ungroup()
# 
# 
# #ts_tsibble %>% cross_join(model_def_expr)
# first_table <- ts_tsibble %>% filter(Variable == 'Total orders applied for') %>% pull(data) 
# 
# first_table[[1]] %>% 
#   fabletools::model(hw_damp_auto = ETS(Count ~ error("M") + trend("Ad") + season("M"), opt_crit = "mse"))

##### Test output to Excel #####

output_data_xls <- function(.x){
  
  Variable <- .x$Variable
  ts_grp <- .x$grp_df
  ts_act <- .x$data
  ts_mod <- .x$ts_models
  ts_fcst <- .x$forecasts
  ts_prev_fcst <- .x$prev_fcst
  fc_period <- .x$fc_period
  acc_eval_type <- .x$acc_eval_type
  acc_summary <- .x$acc_summary
  acc_report <- .x$acc_report    
  acc_model_fcst <- .x$acc_model_fcst
  model_expr <- .x$model_expr
  model_earliest_date <- .x$data_earliest_date
  model_latest_date <- .x$data_latest_date  
  
  xls_filename <- paste(fc_period, "fc", "_", Variable, get_datetime_file_fmt(), sep="_") %>% 
    to_lcase_valid_names(allow_number=TRUE) %>% 
    paste0(".xlsx") 
  
  # print(xls_filename)
  
  act_fcst_df <- comb_act_fcst(ts_act, ts_fcst, ts_prev_fcst)
  act_modified <- act_fcst_df %>% 
    dplyr::filter(metric == "actuals")
  
  # Get Excel object
  wb <- load_xls_file(xls_filename)
  
  # Add combined data (actuals, forecasts and previous forecasts) to Excel
  add_worksheet(wb, "Summary")
  openxlsx::writeData(wb, sheet = "Summary",  act_fcst_df)
  
  # Add Actuals to Excel with plots
  add_worksheet(wb, "Actuals")
  openxlsx::writeData(wb, sheet = "Actuals",  act_modified)
  plot_ts_decomp(ts_act, Variable, wb, "Actuals")
  
  
  # Add model formulas
  model_formulas <- model_expr %>% 
    purrr::map_dfr(function(x) { rlang::expr_deparse(x) }) %>% 
    tidyr::pivot_longer(everything(), names_to = "model_name", values_to = "model_formula")
  
  add_worksheet(wb, "Model formulas")
  openxlsx::writeData(wb, sheet = "Model formulas", model_formulas)  
  data_msg <- paste("Model is based on data between", model_earliest_date, "and", model_latest_date)
  openxlsx::writeData(wb, sheet = "Model formulas", data_msg, startRow = nrow(model_formulas) + 3, startCol = 1) 
  
  
  # Add models and forecasts to Excel
  output_model_summary_xls(ts_act, ts_mod, ts_fcst, wb)
  output_forecast_xls(ts_act, ts_mod, ts_fcst, model_expr, wb)
  
  # Check if evaluation exists
  if (!is.na(acc_eval_type)) {
    # Add evaluation summary reports
    add_worksheet(wb, "Evaluation summary")
    openxlsx::writeData(wb, sheet = "Evaluation summary",  paste("Evalution type:", acc_eval_type))
    openxlsx::writeData(wb, sheet = "Evaluation summary",  acc_summary, startRow = 3, startCol = 1)
    openxlsx::writeData(wb, sheet = "Evaluation summary",  dplyr::filter(acc_report, .model=="best_model"), startRow = nrow(acc_summary) + 5, startCol = 1)
    
    # Add evaluation forecasts and actuals
    eval_fsct_act <- join_forecast_actual(acc_model_fcst, ts_act)
    add_worksheet(wb, "Evaluation forecasts")
    openxlsx::writeData(wb, sheet = "Evaluation forecasts",  eval_fsct_act)    
  }  
  
  # Save Excel file
  openxlsx::saveWorkbook(wb, xls_filename, overwrite = T)
  
  # Remove temporary image files
  jpeg.files <- list.files(pattern='^tmp_img.*\\.jpeg$')
  file.remove(jpeg.files)
}


# Prep data for output to Excel
ts_tibble_07_prep_output <- ts_tibble_06_cv_eval %>% 
  dplyr::rowwise() %>% 
  # Combine the formula expressions for single and combination models
  dplyr::mutate(model_expr = list(append(model_single, model_cmbn))) %>% 
  # Add all column variables into a list
  dplyr::mutate(object_list = list(purrr::list_flatten(as.list(across(dplyr::all_of(everything())))))) %>% 
  dplyr::ungroup()
# dplyr::mutate(acc_report = map(ts_eval, 2))

# Output data to Excel
ts_tibble_07_prep_output %>%
  # filter(case_type_name_group == "Private Law") %>%
  # filter(MonitorID == 23) %>%
  dplyr::select(object_list) %>%
  purrr::walk(.x = .$object_list, .f = ~output_data_xls(.x))


