##### Functions #####


#' Loads an existing .xlsx file
#'
#' Returns a workbook object of the .xlsx file if it exists. Otherwise a blank workbook object.
#'
#' @param xls_file_name Name of Excel file to load. If the file does not exist, it will return a blank openxlsx workbook object.
#' @examples
#' \dontrun{
#'   wb <- load_xls_file("Example.xlsx)
#' }
#' 
#' @return A openxlsx workbook object
#' 
load_xls_file <- function(xls_file_name){
  wb <- tryCatch({
    openxlsx::loadWorkbook(xls_file_name)
  }, error = function(e) {
    warning(paste0("File '", xls_file_name, "' does not exists. New Workbook object created."))
    wb <- openxlsx::createWorkbook()
    wb
  })  
  return(wb)
}


#' Add worksheet to a workbook
#'
#' Add a worksheet to a openxlsx workbook object
#'
#' @param wb A openxlsx workbook object.
#' @param sheetName Name of worksheet to create in workbook.
#' @examples
#' \dontrun{
#'   wb <- add_worksheet(wb, "Example1")
#' }
#' 
add_worksheet <- function(wb, sheetName, ...){
  if(!(sheetName %in% names(wb))){
    openxlsx::addWorksheet(wb, sheetName = sheetName, ...)
  } else {
    warning(paste("The worksheet", sheetName, "already exists."))
  }
}


#' Make syntactically valid names
#'
#' Converts string to lower case and syntactically valid variable and file names
#'
#' @param namelist Character. Vector to be coerced to syntactically valid names.
#' @param unique Logical. If \code{TRUE}, the resulting elements are unique. Default is \code{FALSE}
#' @examples
#' \dontrun{
#'   to_lcase_valid_names(c("98and b", "?and89")
#' }
#' 
#' @return Character vector of syntactically valid names
#' 
to_lcase_valid_names <- function(namelist, allow_number = FALSE, unique = FALSE) {
  
  namelist_tmp <- namelist
  
  if (allow_number) namelist_tmp <- paste0("x", namelist)
  
  namelist_tmp <- gsub("[^[:alnum:]]*$", "", gsub('\\.+','_', tolower(make.names(namelist_tmp, unique = unique))))
  
  if (allow_number) namelist_tmp <- stringr::str_sub(namelist_tmp, 2, -1L)
  
  return(namelist_tmp)
}


#' Get string of current date and time 
#'
#' Returns a string of the current date and UTC time
#'
#' @return String of the current date and UTC time.
#' 
get_datetime_file_fmt <- function() {
  ### Returns the current date and time in a pre-defined format
  ### Note that the time is for UTC
  format(Sys.time(), "%y%m%d_%H%M%S")
}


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


#' Output plot of actuals and x11 decomposition plot to Excel file
#' 
#' Output plot of actuals and x11 decomposition plot to Excel file. If \code{wb} or \code{sheetname} is blank, the outputs will print to screen only.
#' 
#' @param ts_fpp3 tsibble. Time series of actuals.
#' @param case_type Character. Text for describing the case type.
#' @param wb workbook. A openxlsx workbook object. If blank, the outputs will print to screen only.
#' @param sheetname Character. Name of worksheet to save the plots. If blank, the outputs will print to screen only.
#' 
#' @return A dataframe of the Actuals, all Forecasts and Previous Forecasts.
#' 
plot_ts_decomp <- function(ts_fpp3, case_type, wb = NULL, sheetname=NULL){
  ### Function to plot time series and its decomposition
  ### Arguments:
  ###   ts_fpp3 - The (tsibble) time series to forecast
  ###   case_type - The Family case type
  ###   wb - The workbook to write outputs to
  ###   sheetname - The sheet name within wb to write outputs to
  
  # Flag to indicate whether a x11 decomposition produces a NULL model.
  null_model <- FALSE 
  
  ### Plot time series and save to image file
  g_plot <- ggplot2::autoplot(ts_fpp3) +
    ggplot2::ggtitle(paste0("{", case_type, "} time series")) +
    ggplot2::ylab("Count") + 
    ggplot2::xlab("Year") + 
    ggplot2::coord_cartesian(ylim=c(0, NA))
  
  
  
  ############################## DECOMPOSITION #####################################
  #There are three types of time series patterns: trends, seasonality and cycles. 
  #A decomposition allows you to extract these three components and visualise them separately. 
  #It can give an insight into the data and help with forecasting accuracy. 
  
  #Will be using an X11 decomposition here. 
  #It's based on classical decomposition, but it's been improved to overcome the drawbacks of classical decomposition. 
  #It only works with quarterly and monthly data. It can handle both additive and multiplicative decompositions. 
  #It does this automatically and technique is quite robust to outliers and level shifts in the time series. 
  
  x11_fpp3 <- ts_fpp3 %>% 
    fabletools::model(x11 = feasts::X_13ARIMA_SEATS(Count ~ x11())) %>% 
    dplyr::select(dplyr::all_of(fabletools::mable_vars(.)))
  
  # Plot if the x11 decomposition model is not NULL
  if (x11_fpp3[[1]][[1]][["model"]][["model"]] == "null_mdl") null_model <- TRUE
  
  if (null_model == FALSE) {
    ts_fpp3_comp <- x11_fpp3 %>%
      fabletools::components()
    
    g_decomp <- ts_fpp3_comp %>%
      ggplot2::autoplot() +
      ggplot2::ggtitle(paste0("X11 decomposition of {", case_type, "} data")) +
      ggplot2::xlab("Years")
  }
  
  ### Output to Excel if wb and sheetname are not NULL
  if(is.null(wb) | is.null(sheetname)){
    print(g_plot)
    
    if (null_model == FALSE) print(g_decomp)
    
  } else {
    # save plots to files
    
    print(g_plot)
    openxlsx::insertPlot(wb, sheet = sheetname, startRow = 1, startCol = 7, width = 5, height = 3.5, units = "in")
    
    if (null_model == FALSE) {
      print(g_decomp)
      openxlsx::insertPlot(wb, sheet = sheetname, startRow = 20, startCol = 7, width = 7, height = 5, units = "in")
    }
  }
}

#' Combine Actuals, Forecasts and Previous Forecasts into a dataframe
#' 
#' Combines Actuals, all model Forecasts and Previous Forecasts into a dataframe.
#' 
#' @param ts_act tsibble. Time series of the actuals.
#' @param ts_fcst fable. Forecasted values
#' @param ts_prev_fcst dataframe. Previous forecasts.
#' 
#' @return A dataframe of the Actuals, all Forecasts and Previous Forecasts.
#' 
comb_act_fcst <- function(ts_act, ts_fcst, ts_prev_fcst){
  
  # group_keys_vec <- tsibble::key_vars(ts_act)
  # group_last_var <- group_keys_vec[length(group_keys_vec)]
  
  date_var <- tsibble::index_var(ts_act)
  
  # Format Actuals data
  df_actual <- data.frame(ts_act, 
                          metric = "actuals"
  ) %>% 
    # dplyr::relocate(metric, .after = !!sym(group_last_var) )
    dplyr::relocate(metric, .before = !!sym(date_var))
  
  # dist <- rlang::sym(fabletools::distribution_var(ts_fcst))
  predict_var <- fabletools::response_vars(ts_fcst)
  date_var <- tsibble::index_var(ts_fcst)
  
  # Format Forecast data
  df_fct <- data.frame(ts_fcst) %>% 
    dplyr::select(-dplyr::all_of(predict_var)) %>% 
    dplyr::rename(metric = .model,
                  !!predict_var := .mean)
  
  # Format Previous Forecast data
  df_prev_fcst <- data.frame(ts_prev_fcst)
  
  # Combine Actuals, Forecast and Previous Forecasts
  df_all <- dplyr::bind_rows(df_actual, df_fct, df_prev_fcst) %>% 
    dplyr::mutate(!!date_var := as.Date(!!sym(date_var)))
  
  return(df_all)
}


#' Output model forecasts and plots to Excel file
#' 
#' Output all model forecasted values and plot (with actuals and forecatsts) to Excel file. Saves one model per Excel sheet.
#' 
#' @param ts_df tsibble. Time series of the actuals.
#' @param ts_mod mable. Fitted model.
#' @param ts_fcst fable. Forecasted values
#' @param wb workbook. A openxlsx workbook object. If blank, the outputs will print to screen only.
#' 
output_forecast_xls <- function(ts_df, ts_mod, ts_fcst, model_expr, wb = NULL){
  
  predict_var <- response_vars(ts_fcst)
  date_var <- tsibble::index_var(ts_fcst)
  
  col_pos <- 11
  
  # Unpack the confidence intervals and store as data frame
  df_fct <- ts_fcst %>%
    fabletools::hilo(level = c(80, 95)) %>% 
    dplyr::mutate(
      `lower_80` = `80%`$lower,
      `upper_80` = `80%`$upper,
      `lower_95` = `95%`$lower,
      `upper_95` = `95%`$upper,    
    ) %>% 
    dplyr::select(-c("80%", "95%")) %>% 
    data.frame() %>% 
    dplyr::select(-dplyr::all_of(predict_var)) %>% 
    dplyr::mutate(!!date_var := as.Date(!!sym(date_var)))
  
  model_formulas <- model_expr %>% 
    purrr::map(function(x) { rlang::expr_deparse(x) })  
  
  # Loop through forecast models. Output model summary and plots
  for (var in unique(ts_fcst$.model)) {
    
    df_case_fct <- df_fct %>% 
      dplyr::filter(.model == var)
    
    # Select single model
    ts_mod_select <- ts_mod %>% 
      dplyr::select(dplyr::all_of(var))
    
    # Model report
    model_str <- ts_mod_select %>% 
      fabletools::report() %>% 
      capture.output(split=TRUE)
    
    # Plot with actuals and forecasts
    plot_fcst <- ts_fcst %>%
      dplyr::filter(.model == var) %>%
      ggplot2::autoplot(ts_df)+
      ggplot2::labs(x = "Year", y = "Count", title = paste(var, "forecast")) +
      ggplot2::coord_cartesian(ylim=c(0, NA)) +
      ggplot2::guides(colour = guide_legend(title = "Forecast")) +
      ggplot2::theme(legend.position="none")
    
    if(is.null(wb)){
      # Print to screen
      print(plot_fcst)
      
      ts_mod_select %>%
        feasts::gg_tsresiduals() %>% 
        print()
    } else {
      # Output model fit and plots to Excel
      add_worksheet(wb, var)
      
      mod_summ_length <- length(model_str)
      
      # Model formula specified by user
      mdl_single <- ts_mod_select[[1]][[1]]
      
      
      # Forecast numbers
      openxlsx::writeData(wb, sheet = var, df_case_fct)
      
      # Model info
      openxlsx::writeData(wb, sheet = var, model_str, startRow = 1, startCol = col_pos)
      
      # Keep track of additional rows to format
      add_row <- 0
      
      # Output model formula if the model is not a combination model
      # if (class(mdl_single$fit) != "model_combination"){
      model_formula <- paste0("Model formula: ", model_formulas[var])
      add_row <- 2
      openxlsx::writeData(wb, sheet = var, model_formula, startRow = mod_summ_length + add_row, startCol = col_pos)
      # }
      
      # Add format
      openxlsx::addStyle(wb, sheet = var, opxls_terminal_style, rows = 1:(mod_summ_length + add_row), cols = col_pos)
      
      # Forecast plot
      print(plot_fcst)
      openxlsx::insertPlot(wb, sheet = var, startRow = 1, startCol = col_pos + 1, width = 5, height = 3.5, units = "in")
      
      # Residual plot
      img_resid_file_name = paste0(paste0("tmp_img_resid_", var, ".jpeg"))
      
      png(img_resid_file_name)
      ts_mod_select %>%
        feasts::gg_tsresiduals() %>% 
        print()
      
      dev.off()
      
      openxlsx::insertImage(wb, sheet = var, file= img_resid_file_name, startRow = 20, startCol = col_pos + 1, width = 5, height = 3.5, units = "in")        
    }
  }
}


#' Output summary of models and plot of forecasts to Excel file
#' 
#' Outputs accuracy and glance reports of all models and plot of actuals and forecasts to Excel file.
#' 
#' @param ts_df A tsibble object.
#' @param ts_mod A mable object of the fitted model.
#' @param ts_fcst A fable object of the forecasts..
#' @param wb A openxlsx workbook object. If blank, the outputs will print to screen only.
#' 
output_model_summary_xls <- function(ts_df, ts_mod, ts_fcst, wb = NULL){
  sheetname = "Model Summary"
  
  # Plot actuals and forecasts
  plot_all <- ggplot2::autoplot(ts_fcst, ts_df, level = NULL) + 
    ggplot2::labs(x = "Year", y = "Count", title = "Forecast: All models") +
    ggplot2::coord_cartesian(ylim=c(0, NA)) + 
    ggplot2::theme(legend.position="bottom")
  
  # Summary about the models
  glance_str <- fabletools::glance(ts_mod) %>% capture.output(split=TRUE)
  accuracy_str <- fabletools::accuracy(ts_mod) %>% capture.output(split=TRUE)
  
  if(is.null(wb)){
    print(plot_all)
  } else {
    # Output to Excel
    row_start <- 1
    row_end <- length(accuracy_str)
    
    # Accuracy
    add_worksheet(wb, sheetName = sheetname)
    openxlsx::writeData(wb, sheet = sheetname, accuracy_str)
    openxlsx::addStyle(wb, sheet = sheetname, opxls_terminal_style, rows = row_start:row_end, cols = 1)
    
    row_start <- row_end + 2
    row_end <- row_start + length(glance_str)
    
    # Glance
    openxlsx::writeData(wb, sheet = sheetname, glance_str, startRow = row_start, startCol = 1)
    openxlsx::addStyle(wb, sheet = sheetname, opxls_terminal_style, rows = row_start:row_end, cols = 1)
    
    row_start <- row_end + 2
    
    # Plot
    print(plot_all)
    openxlsx::insertPlot(wb, sheet = sheetname, startRow = row_start, startCol = 1, width = 7, height = 5, units = "in") 
  }
}


#' Return an NA_real_ tibble
#' 
#' Return an NA_real_ tibble for combination model. This function is needed, otherwise glance would throw an Error when it encounters
#' combination models.
#' 
#' @param .x A model object.
#' 
#' @return A tibble with NA_real_.
#' 
glance.model_combination <- function(x, ...){
  tibble(sigma2 = NA_real_)
}


#' Trim observations from tsibble object
#' 
#' Remove observations at start and/or end of a tsibble object
#' 
#' @param .x A mable object.
#' 
#' @return A mable without models that are combination models.
#' 
trim_tsibble <- function(.x, trim_start=0, trim_end=0){
  
  num_rows <- tsibble::key_size(ts_fpp3)
  
  if(min(num_rows) != max(num_rows)) {
    warning("The time series object contains different number of observations per group. Results may not be as expected.")
  }
  
  max_row <- max(num_rows)
  
  if (trim_start + trim_end > max_row) {
    stop("The number of elements to trim is higher than the number of dates.")
  } else {
    .x <- .x %>% 
      tsibble::group_by_key() %>% 
      dplyr::slice((1+trim_start):(n() - trim_end)) %>% 
      dplyr::ungroup()
  }
  
  return(.x)
}


#' Evaluation of time series models
#' 
#' Fits models to time series training data and evaluates the forecast against the original time series. It (re)fits models to the 
#' training data either from a list of specified models or from already fitted models. It returns a list of the accuracy reports, 
#' fitted model and forecasted values.
#' 
#' @param ts_train tsibble. Time series data used for training. This is a subset of \code{ts_original}.
#' @param ts_original tsibble. Original time series containing the full time series.
#' @param model_list List. List (rlang::list2) of models to fit to ts_train. If blank, it will use \code{model_object} for refitting.
#' @param model_object mable. Fitted model to apply to ts_train.
#' @param refit Logical. If \code{FALSE} fit the training data using an already fitted model (model_object). Otherwise, fit using list of models (model_list). Default is \code{FALSE}.
#' @param h Numeric. The forecast horizon.
#' @param eval_type tsibble. Either \code{single} for single or \code{cv} for cross validation. Default is \code{single}.
#' @param cv_init Numeric. A positive integer for an initial window size.
#' @param cv_step Numeric. A positive integer for incremental step.
#' @param cv_split Numeric. Number of splits of the data to use in cross-validation.
#' 
#' @return A list of different objects to describe the evaluation method, accuracy metrics, fitted model and forecasted values.
#' 
ts_evaluation <- function(ts_train, ts_original, model_list = NULL, model_object = NULL, refit = FALSE, model_comb = NULL, h=1, eval_type=c("single", "cv"), cv_init = 1, cv_step = 1, cv_split = 0){
  # ts_evaluation <- function(time_s, h=1, trim_end=TRUE, step = 1, init = 1){
  
  #' Remove combination models from mable object
  #' Input is a mable fitted model.
  non_combination_models <- function(.x){
    .x %>% 
      dplyr::select(key_vars(.x), where(~is_model(.x[[1]]) && class(.x[[1]]$fit) != "model_combination"))
  }  
  
  eval_type <- match.arg(eval_type)
  
  if (refit == FALSE & is.null(model_list)) stop("Please supply a list of models")
  
  if (refit == TRUE & is.null(model_object)) stop("Please supply a mable object")
  
  # keys <- tsibble::key_vars(time_s)
  # indexes <- tsibble::index_var(time_s)
  
  training_set <- ts_train
  
  if (cv_split > 0 & eval_type == "cv") {
    if (cv_split == 1) {
      eval_type <- "single" 
    } else {
      # Determine initial observations
      num_rows <- tsibble::key_size(ts_train)
      
      if(min(num_rows) != max(num_rows)) {
        warning("The time series object contains different number of observations per group. Results may not be as expected.")
      }      
      
      cv_init <- max(num_rows) - (cv_step * cv_split) + cv_step
    }
  }  
  
  if (eval_type == "cv") {
    # Stretch tsibble
    training_set <- training_set %>%
      stretch_tsibble(.init = cv_init, .step = cv_step)
    
    num_splits <- max(training_set[".id"])
  }
  
  # Apply models to time series
  if (refit == FALSE) {
    # For single and cross-validation evaluation
    eval_desc <- paste0("Fit from model list-", toupper(eval_type), ifelse(eval_type=="cv", paste0(": ", num_splits, " splits"), ""), " for ", h, " step(s) ahead")
    print(eval_desc)
    
    model_fit <- apply_models(training_set, model_list) %>% 
      apply_combination_models(model_comb)
  } else {
    # Re-fit
    
    eval_desc <- paste0("Refit-", toupper(eval_type), ifelse(eval_type=="cv", paste0(": ", num_splits, " splits"), ""), " for ", h, " step(s) ahead")
    print(eval_desc)        
    
    if (eval_type == "single") {
      # Single time series validation with refit
      
      model_fit <- model_object %>% 
        non_combination_models() %>% 
        refit(training_set) %>% 
        apply_combination_models(model_comb)
      
    } else {
      # Cross validation with refit
      
      ### Transform model object to include .id
      
      # Get non-combination models
      model_object_tb <- model_object %>% 
        non_combination_models() %>% 
        as_tibble()    
      
      # Replicate number of rows in tibble to be same as number of .id's in stretch tsibble
      model_object_str <- model_object_tb[rep(seq_len(nrow(model_object_tb)), times=max(training_set[".id"])), ]
      
      # Add id.
      model_object_str <- model_object_str %>% 
        group_by(across(all_of(key_vars(ts_train)))) %>% 
        mutate(.id = 1:n()) %>% 
        ungroup()
      
      # Convert back to mable
      model_def <- model_object_str %>% 
        as_mable(key=c(".id", key_vars(model_object)), model=intersect(mable_vars(model_object), colnames(model_object_str)))
      
      # Refit and apply combination models
      model_fit <- model_def %>% 
        refit(training_set) %>% 
        apply_combination_models(model_comb)   
    }    
  }
  
  # Forecasting
  model_forecast <- model_fit %>%   
    forecast(h = h)
  
  # Accuracy evaluation
  acc <- accuracy(model_forecast, ts_original)
  
  
  # Model with the lowest score for each error metric
  ts_key_vars <- key_vars(ts_train)
  # ts_key_vars <- key_vars(model_fit)
  # mable_key_vars <- key_vars(training_set)
  model_names <- unique(acc$.model)
  
  # acc_report <- acc %>% 
  #   dplyr::select(-.type) %>%
  #   tidyr::pivot_longer(cols = -c(.model, {{ts_key_vars}}), names_to = 'metric') %>%
  #   tidyr::pivot_wider(names_from = .model, values_from = value) %>%
  #   dplyr::rowwise() %>%
  #   dplyr::mutate(best_model = names(across(-c(metric, {{ts_key_vars}})))[which.min(abs(c_across(-c(metric, {{ts_key_vars}}))))]) %>% 
  #   dplyr::mutate(across(all_of(model_names), round, 5)) %>% 
  #   tidyr::pivot_longer(cols = -c(metric, {{ts_key_vars}}), names_to = '.model', values_transform = as.character) %>% 
  #   tidyr::pivot_wider(names_from=metric, values_from=value) %>% 
  #   dplyr::ungroup()
  
  # Accuracy report with best model for each error metric
  acc_report <- acc %>% 
    tidyr::pivot_longer(cols = -c(.model, .type, {{ts_key_vars}}), names_to = 'metric') %>%
    tidyr::pivot_wider(names_from = .model, values_from = value) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(pos = max((which.min(abs(c_across(-c(metric, .type, {{ts_key_vars}}))))), 0),
                  best_model = ifelse(pos != 0, names(across(-c(metric, .type, {{ts_key_vars}})))[pos], NA)) %>% 
    dplyr::select(-pos) %>% 
    dplyr::mutate(across(all_of(model_names), \(x) round(x, digits = 5))) %>% 
    tidyr::pivot_longer(cols = -c(metric, .type, {{ts_key_vars}}), names_to = '.model', values_transform = as.character) %>% 
    tidyr::pivot_wider(names_from=metric, values_from=value) %>% 
    dplyr::ungroup() %>% 
    dplyr::select(names(acc))
  
  # ungroup() %>%
  # select(-{{model_names}}) %>%
  # pivot_wider(names_from = metric, values_from = best_model)
  
  return(list(acc_eval_type = eval_desc,
              acc_summary = acc,
              acc_report = acc_report,
              acc_model_fit = model_fit,
              acc_model_fcst = model_forecast))
}






#' Join forecasted and actual data aligned by date
#' 
#' Join forecasted and actual data aligned by date for comparing forecasts and actual data
#' 
#' @param ts_fcst fable. Forecasted values
#' @param ts_act tsibble. Time series of actuals
#' 
#' @return A tsibble object with forecast and actual figures aligned by date.
#' 
join_forecast_actual <- function(ts_fcst, ts_act){
  resp <- response_vars(ts_fcst)
  dist <- sym(distribution_var(ts_fcst))
  date_var <- tsibble::index_var(ts_fcst)
  
  by <- intersect(c(".model", key_vars(ts_act)), colnames(ts_fcst))
  # grp <- c(syms(by), groups(ts_fcst))  
  by <- union(by, index_var(ts_fcst))
  
  ts_fcst <- as_tsibble(ts_fcst)
  
  fc <- transmute(ts_fcst, !!!syms(by), forecasts = mean(!!dist))
  
  act <- transmute(ts_act, !!index(ts_act), actuals = !!sym(resp))
  
  fc_act <- left_join(fc, act, by = intersect(colnames(act), 
                                              by), suffix = c("", ".y"))  
  
  fc_act_df <- data.frame(fc_act) %>% 
    dplyr::mutate(!!date_var := as.Date(!!sym(date_var)))
  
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