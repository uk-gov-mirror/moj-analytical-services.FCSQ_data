# This is called by the main model. Not all the variables are currently used but the c_fc_period and c_fc_upto_period are the most
# important in setting up what period yoy want to forecast to

##### Variable settings

#### Forecast settings ####

# Model definition file 
c_s3_filepath_mdn_def <- "s3://alpha-civil-and-family-forecast/forecast/fc_inputs/model_definition/cft_model_definition_family_202505.xlsx"

# A forecast horizon or Date to forecast upto. If Date then needs to be same date representation as used in the index column of the tsibble data.
c_fc_upto_period <- tsibble::yearmonth(lubridate::dmy("01-07-2025"))

# Define current forecast period
c_fc_period <- "202505"

# Set the folder in which the final output will be uploaded to in S3
c_s3_path_output <- "s3://alpha-civil-and-family-forecast/forecast/fc_outputs/202505/family/"

# Caseload data Civil and Family file path
c_s3_filepath_caseload <- "s3://alpha-civil-and-family-forecast/forecast/fc_inputs/caseload/fc_input_actuals_20250219_1437.csv"

# TEMP STEP FOR MAY 2025: add Financial Remedy caseload data
c_s3_filepath_fr <- "s3://alpha-civil-and-family-forecast/forecast/fc_inputs/caseload/financial_remedy_20250225.csv"

# Specify Whether to process Family Court data
c_process_family_data <- TRUE

# Specify whether to process Civil Court data (excludes SDT). SDT forecast is generated differently.
c_process_civil_data <- FALSE


#### Previous forecasts settings ####

# Set inputs for the previous Scenario B forecasts
c_s3_filepath_prev_fc       <- "s3://alpha-civil-and-family-forecast/fim/fim_inputs/caseload/Sc_B_Sep24_caseload_input.csv"
c_prev_fc_period_start_date <- lubridate::dmy("01-08-2024") # Start date of the previous forecasts we want to extract from
c_prev_fc_period_end_date   <- lubridate::dmy("01-03-2026") # End  of the previous forecasts we want to extract 
c_prev_fc_period            <- "Sep24"                      # Name of the previous forecast (more for reference and does not affect the data extracted)


##### Dates to filter the Data for model fitting ####

# The earliest date in the tsibble object that is used for model fitting. The variable needs to be text. See tsibble::filter_index
# Replace with NULL if using the whole time series
c_data_to_fit_start_month <- format((lubridate::dmy("01-01-2018")), "%Y %m")   


#### Lookup files ####

# FAM ID (to MonitorID) lookup file s3 path
c_s3_filepath_id_lookup <- "s3://alpha-civil-and-family-forecast/Transformer/inputs/config_matching.csv"


#### Evaluation settings ####
c_eval_model       <- TRUE   # Whether to perform model evaluation
c_eval_refit       <- TRUE   # Whether to use an already fitted model
c_eval_type        <- "cv"   # Type of evaluation - 'cv' or 'single'
c_eval_cv_split    <- 12     # Number of splits for Cross validation
c_eval_num_periods <- 6      # Number of periods to forecast in the model evaluation. Specify NULL if period should be same as the forecasting period


### Saving R model to s3 ####

# Specify whether to save the R model file
c_save_models <- TRUE

# s3 path for R data of all candidate models
c_s3_path_fcst_all_models <- "s3://alpha-civil-and-family-forecast/data/output/forecasts/202505/models/" 

# file name
c_fsct_all_model_filenname <- "fcst_family_2025_05_may25.rds" 