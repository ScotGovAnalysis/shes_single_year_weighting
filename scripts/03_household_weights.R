#########################################################################
# Name of file - 03_household_weights.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Creates household selection and entry weights and
# calibrates responding households to population totals.
#
# Outputs - CSV file containing calibrated household weights and the
# variables required by subsequent weighting stages.
#########################################################################

# Household weights -----

### 0 - Setup ----

# Clear environment
rm(list = ls())

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 03_household_weights script")


### 1 - Import data ----

message("Import data")

# Import prepared survey data and household calibration totals
main_data <- shes_load_input_file(file.path(config$output_folder, "main_data.csv"))
totals <- shes_load_input_file(config$household_totals_file)


### 2 - Prepare household data ----

message("Prepare household data")

# Restrict to household records and replace invalid household and dwelling counts
household <- main_data %>%
  dplyr::filter(hh == 1) %>%
  
  # create nofhh and nofdu as not provided in 2022
  {if (config$survey_year == 2022) {
    mutate(.,
           nofhh = 1,
           nofdu = 1)
  } else {.}
  } %>%
  
  dplyr::mutate(
    nofhh = dplyr::case_when(
      nofhh %in% c(0, -1) | is.na(nofhh) ~ 1,
      TRUE ~ nofhh
    ),
    nofdu = dplyr::case_when(
      nofdu %in% c(0, -1) | is.na(nofdu) ~ 1,
      TRUE ~ nofdu
    )
  )

# Create household age and sex totals for calibration
household <- household %>%
  shes_create_hh_agesex_totals()

# Collapse to one record per household and create household characteristics
household <- household %>%
  shes_create_household_dataset()

# Create Health Board calibration totals
household <- household %>%
  shes_create_hb_totals()

# Apply dwelling recodes ----

recode_year <- paste0("y", config$survey_year)

if (recode_year %in% names(config$dwelling_recodes)) {
  
  dwelling_recodes <- config$dwelling_recodes[[recode_year]]
  
  household <- household %>%
    dplyr::left_join(
      dwelling_recodes,
      by = "serial_n",
      suffix = c("", "_recode")
    ) %>%
    dplyr::mutate(
      nofdu = dplyr::coalesce(nofdu_recode, nofdu),
      nofhh = dplyr::coalesce(nofhh_recode, nofhh)
    ) %>%
    dplyr::select(
      -nofdu_recode,
      -nofhh_recode
    )
}

nofdu_check <- household %>%
  dplyr::filter(nofdu > 8)

nofhh_check <- household %>%
  dplyr::filter(nofhh > 8)

if (nrow(nofdu_check) > 0) {
  warning(
    "Check nofdu for serial_n: ",
    paste(nofdu_check$serial_n, collapse = ", "),
    paste0('. nofdu is greater than or equal to 8. \n',
           'If a correction is necessary, add to config file.'),
    call. = FALSE
  )
}

if (nrow(nofhh_check) > 0) {
  warning(
    "Check nofhh for serial_n: ",
    paste(nofhh_check$serial_n, collapse = ", "),
    paste0('. nofhh is greater than or equal to 8.\n',
           'If a correction is necessary, add to config file.'),
    call. = FALSE
  )
}



### 3 - Create dwelling and entry weights ----

# Calculate dwelling selection weights
household <- household %>%
  shes_create_dwelling_weights()

# Add design weights and SIMD measures from the sample data
household <- household %>%
  dplyr::left_join(
    main_data %>%
      dplyr::select(serial_n, w1, starts_with("simd")) %>%
      dplyr::distinct(),
    by = "serial_n"
  )

# Create SIMD calibration totals
household <- household %>%
  shes_create_simd_totals()

# Create household weight entering calibration
household <- household %>%
  shes_create_hh_preweight(population = config$household_population)

### 4 - Calibrate household weights ----

message("Export pre-calibrated weights to amorphic")

if(config$amorphic_export %in% c('staging', 'production')){
  shes_write_amorphic_data(
    data = household,
    target_env = config$amorphic_export,
    target_domain = "ocs2",
    target_dataset = paste0('shes', config$short_year, "_hhwt_precalib_", config$version),
  )
}

message("Calibrate household weights")

# Calibrate household weights to population totals
result <- household %>%
  shes_run_calibration(
    totals = totals,
    ids = ~serial_n,
    model = config$household_calibration_model,
    bounds = c(-Inf, Inf),
    weight_name = "shes_hh_wt",
    population_total = config$household_population,
    calfun = "raking"
  )

### 5 - Export household weights ----

message("Export household weights")

# Retain identifiers, calibration variables and household weights for subsequent stages
df <- result$data %>%
  shes_prepare_for_export(vars = config$household_calibration_model)

write_csv(df, file.path(config$output_folder, "SHeShh.csv"))
write_csv(household, file.path(config$output_folder, "household_for_pooling.csv"))

message("03_household_weights.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())
