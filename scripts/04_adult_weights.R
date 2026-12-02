#########################################################################
# Name of file - 04_adult_weights.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Creates adult interview weights by applying a non response
# adjustment to the household weight and calibrating responding adults
# to population totals.
#
# Outputs - CSV file containing calibrated adult interview weights and
# the variables required by subsequent weighting stages.
#########################################################################

# Adult weights -----

### 0 - Setup ----

# Clear environment
rm(list = ls())

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 04_adult_weights script")


### 1 - Import data ----

message("Import data")

# Import prepared survey data, household weights and adult calibration totals
main_data <- shes_load_input_file(file.path(config$output_folder, "main_data.csv"))
household_weights <- shes_load_input_file(file.path(config$output_folder, "SHeShh.csv"))
totals <- shes_load_input_file(config$adult_totals_file)


### 2 - Prepare adult data ----

message("Prepare adult data")

# Add calibrated household weight to each individual
adult <- main_data %>%
  dplyr::left_join(
    household_weights %>%
      dplyr::select(serial_n, shes_hh_wt),
    by = "serial_n"
  )

# Create variables required for the adult non response model
adult <- adult %>%
  shes_prepare_adult_nr_data()

# Create scaled household weight for use in the non response model
logit <- adult %>%
  dplyr::filter(xadnum > 1) %>%
  dplyr::mutate(tempwt = shes_hh_wt / mean(shes_hh_wt, na.rm = TRUE))


### 3 - Create adult non response weights ----

message("Run adult non response model")

# Model adult response and create the inverse probability adjustment
adult_nr <- logit %>%
  shes_run_nr_weight(
    outcome = config$adult_outcome,
    keep_vars = config$adult_keep_vars,
    candidate_vars = config$adult_candidate_vars,
    weight_name = "w5",
    add_var = c(
      "tempwt",
      "agesex",
      "pserial",
      "shes_hh_wt"
    ),
    script_name = 'adult'
  )

# Add the non response adjustment, assign an adjustment of one to
# single adult households, trim extreme values and create the combined weight
adult <- adult %>%
  dplyr::left_join(
    adult_nr$data %>%
      dplyr::select(pserial, w5),
    by = "pserial"
  ) %>%
  dplyr::mutate(
    w5 = dplyr::if_else(xadnum == 1, 1, w5),
    w5 = pmin(w5, 4),
    w5a = shes_hh_wt * w5
  ) %>%
  dplyr::filter(.data[[config$adult_outcome]] == 1)


### 4 - Create adult calibration weight ----

# Create calibration variables and scale the entry weight to the adult population
adult <- adult %>%
  shes_create_hh2() %>%
  shes_apply_hh2_labels() %>%
  dplyr::mutate(
    preweight = config$adult_population *
      w5a / sum(w5a, na.rm = TRUE)
  )


### 5 - Calibrate adult weights ----

message("Export pre-calibrated weights to amorphic")

if(config$amorphic_export %in% c('staging', 'production')){
  shes_write_amorphic_data(
    data = adult,
    target_env = config$amorphic_export,
    target_domain = "ocs2",
    target_dataset = paste0('shes', config$short_year, "_adults_precalib_", config$version),
  )
}

message("Calibrate adult weights")

# Calibrate responding adults to population totals
result <- adult %>%
  shes_run_calibration(
    totals = totals,
    ids = ~pserial,
    model = config$adult_calibration_model,
    bounds = c(-Inf, Inf),
    weight_name = "shes_adint_wt",
    population_total = config$adult_population,
    calfun = "linear"
  )



### 6 - Export adult weights ----

message("Export adult weights")

# Retain identifiers, calibration variables and weights for subsequent stages
df <- result$data %>%
  shes_prepare_for_export(vars = config$adult_calibration_model)

write_csv(df, file.path(config$output_folder, "SHeSadint.csv"))

message("04_adult_weights.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())
