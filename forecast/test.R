dv_app_event_all_qtr
library(ggplot2)
library(tsibble)
library(fpp3)

dv_app_event_all_year %>% ggplot(aes(x = Year, y = `Applications made`)) +                                       
  geom_line(linewidth=0.9, linetype="solid")

#tsibble::tibble(dv_app_event_all_year, index = Year)

dv_ts_qr <- dv_app_event_all_qtr %>% ungroup() %>% mutate(Qr = yearquarter(paste0(Year, " Q", Quarter))) %>% 
  as_tsibble(index = Qr) %>% select(Qr, Apps = `Applications made`)

dv_ts_graph <- dv_ts_qr %>% gg_subseries(Apps)

dv_fit <- dv_ts_qr %>% filter(Qr < yearquarter('2024 Q1')) %>% 
  model(Snaive = SNAIVE(Apps), Mean = MEAN(Apps), hw_damp_auto = ETS(Apps ~ error("M") + trend("Ad") + season("M"), opt_crit = "mse"),
        stl = STL(Apps), arima = ARIMA(Apps))

dv_fit_stl <- dv_ts_qr %>% filter(Qr < yearquarter('2024 Q1')) %>% 
  model(Snaive = SNAIVE(Apps), Mean = MEAN(Apps), hw_damp_auto = ETS(Apps ~ error("M") + trend("Ad") + season("M"), opt_crit = "mse"),
        stl = STL(Apps)) %>% select(stl) %>% components() %>% autoplot


dv_ts_qr %>% stretch_tsibble(.init = 12, .step = 1) %>% 
  model(hw_damp_auto = ETS(Apps ~ error("M") + trend("Ad") + season("M"), opt_crit = "mse")) %>% 
  forecast(h = 1) %>% accuracy(dv_ts_qr, by = c('Qr', '.model'))

dv_forecast <- dv_fit %>% forecast(h = 4)
dv_forecast %>% autoplot(dv_ts_qr, level = NULL)
autoplot(dv_forecast)

#Establishing accuracy
accuracy(dv_forecast, dv_ts_qr)

#Tourism check
tourism %>% 
  model(hw_damp_auto = ETS(Trips ~ error("M") + trend("Ad") + season("M"), opt_crit = "mse")) %>% 
  forecast(h = 1)

#Features
dv_ts_qr %>% features(Apps, feat_stl)

#Establishing model definition
path_to_forecast <- '~/FCSQ_data/forecast/'
dv_complete_data <- readr::read_csv(paste0(path_to_forecast, "dv_complete_data.csv"))
model_def <- openxlsx::read.xlsx(paste0(path_to_forecast, "model_def.xlsx"), sheet = 1) %>% as_tibble()

model_def <- model_def %>% 
  select(-case_type_name_group)

# Parse model definition and group them into lists
model_def_expr <- model_def %>% 
  # dplyr::filter(is_cmbn_model == FALSE) %>% 
  dplyr::rowwise() %>% 
  dplyr::mutate(model_expr = rlang::list2("{model_name}" := rlang::parse_expr(model_def))) %>% 
  dplyr::group_by(across(-c(model_name, model_def, model_expr))) %>% 
  dplyr::summarise(model_expr = list(unlist(model_expr)), .groups="drop") %>% 
  dplyr::ungroup()

model_def_expr <- model_def %>% 
  # dplyr::filter(is_cmbn_model == FALSE) %>% 
  dplyr::rowwise() %>% 
  dplyr::mutate(model_expr = rlang::list2("{model_name}" := rlang::parse_expr(model_def)) %>% list()) %>% 
  dplyr::group_by(across(-c(model_name, model_def, model_expr))) %>% 
  dplyr::summarise(model_expr = unlist(model_expr), .groups="drop") %>% 
  dplyr::ungroup()


test_expr <- model_def %>% 
  # dplyr::filter(is_cmbn_model == FALSE) %>% 
  dplyr::rowwise() %>% 
  dplyr::mutate(model_expr = rlang::list2("{model_name}" := rlang::parse_expr(model_def)) %>% list()) %>% pull(model_expr) 
test_expr %>% unlist() %>% list() %>% View
test_expr %>% unlist() %>% View


#' Applies a list of fable models to tsibble object
#' 
#' Applies a list of fable models to tsibble object and returns the fitted models.
#' 
#' @param ts_data tsibble. Time series of actuals.
#' @param mdl_lst List. List (rlang::list2) of models to fit to ts_data.
#' 
#' @return A mable object of the fitted models.
#' 
apply_models <- function(ts_data, mdl_lst){
  # ts_data %>% fabletools::model(!!!purrr::map(.x = mdl_lst, .f = function(x) x))
  ts_data %>% fabletools::model(!!!purrr::map(.x = mdl_lst, .f = function(x) eval(x)))
}


#' Applies a list of manipulation to fitted models
#' 
#' Applies a list of fable models to tsibble object and returns the fitted models.
#' 
#' @param ts_model mable. Fitted models.
#' @param mdl_lst List. List (rlang::list2) of manipulations..
#' 
#' @return A mable object of the fitted models.
#' 
apply_combination_models <- function(ts_model, mdl_lst){
  # print(ts_data)
  ts_model %>% dplyr::mutate(!!!mdl_lst)
}


#' Check whether input is a date
#' 
#' Check whether the input object is a date
#' 
#' @param x an R object.
#' 
#' @return Boolean. TRUE if object is a date
#' 
is_date_type <- function(x) {
  
  if(tsibble::is_yearmonth(x) | tsibble::is_yearquarter(x) | tsibble::is_yearweek(x) | lubridate::is.Date(x)){
    y <- TRUE
  } else {
    y <- FALSE
  }
  y
}