#########################################################################
# Name of file - 04a_adult_self_completion_weights.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Produces the adult self-completion weight. Eligible
# self-completion records are identified and combined with the main adult
# weights and non-response modelling variables. A non-response adjustment
# is calculated and the resulting weight is calibrated to the adult
# population totals.
#
# Outputs - A CSV file containing the calibrated adult self-completion
# weights. The pre-calibration dataset is also written to Amorphic where
# Amorphic export is enabled.
#########################################################################

# Adult self-completion weights -----

### 0 - Setup ----

# Clear environment
rm(list = ls())

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 04a_adult_self_completion_weights script")


### 1 - Import data ----

message("Import data")

# Import the adult self-completion data, calibrated adult weights, main
# survey data and population totals required for calibration
sc_data <- shes_load_input_file(config$adult_sc_file)

adult_weights <- shes_load_input_file(
  file.path(config$output_folder, "SHeSadint.csv")
)

main_data <- shes_load_input_file(
  file.path(config$output_folder, "main_data.csv")
)

totals <- shes_load_input_file(config$adult_totals_file)


### 2 - Prepare adult self-completion data ----

message("Prepare adult self-completion data")

# Restrict to eligible self-completion records and create the standard survey
# identifiers used to link to the adult weighting data
sc_data <- sc_data %>%
  dplyr::filter(sctype %in% c(3, 4, 5, 6)) %>%
  dplyr::mutate(
    pserial = as.numeric(cpseriala),
    serial_n = as.numeric(chhseriala),
    
    # Count completed and missing self-completion questionnaire items
    nvalues = rowSums(!is.na(dplyr::pick(dsmke081:sdqdburd))),
    nmiss = rowSums(is.na(dplyr::pick(dsmke081:sdqdburd)))
  ) %>%
  
  # Retain records where at least one questionnaire item was completed
  dplyr::filter(nvalues > 0) %>%
  dplyr::select(-cpseriala, -chhseriala)


### 3 - Attach adult weights and prepare modelling variables ----

message("Prepare adult self-completion non-response modelling data")

# Attach the calibrated main adult weight. Variables already present in the
# self-completion data are excluded to avoid creating duplicate columns.
sc_data <- sc_data %>%
  dplyr::left_join(
    adult_weights %>%
      dplyr::select(
        -dplyr::any_of(
          names(adult_weights)[names(adult_weights) %in% names(sc_data)]
        ),
        pserial
      ),
    by = "pserial"
  )

# Create demographic and household variables required for non-response
# modelling. sc_flag prevents processing only required for main adult data.
sc_data <- sc_data %>%
  shes_prepare_adult_nr_data(sc_flag = TRUE)

# Scale the adult weight to mean one for use as the logistic regression
# weight. All records retained in sc_data are self-completion respondents.
sc_data <- sc_data %>%
  dplyr::mutate(
    tempwt = shes_adint_wt / mean(shes_adint_wt, na.rm = TRUE),
    sc_completed = 1
  )


### 4 - Create self-completion non-response modelling dataset ----

message("Create adult self-completion non-response modelling dataset")

# Start with the main adult weighting population and attach the demographic
# and household variables required for non-response modelling
logit <- adult_weights %>%
  dplyr::left_join(
    main_data %>%
      dplyr::select(
        -dplyr::any_of(
          names(main_data)[
            names(main_data) %in% names(adult_weights)
          ]
        ),
        pserial
      ),
    by = "pserial"
  ) %>%
  
  # Attach eligible self-completion records. Adults without a matching record
  # are subsequently treated as non-responders.
  dplyr::left_join(
    sc_data %>%
      dplyr::select(
        -dplyr::any_of(
          names(sc_data)[
            names(sc_data) %in% names(adult_weights)
          ]
        ),
        pserial
      ),
    by = "pserial"
  ) %>%
  
  # Create the self-completion response and interview mode indicators
  dplyr::mutate(
    sc_completed = dplyr::case_when(
      sc_completed == 1 ~ 1,
      TRUE ~ 0
    ),
    indmode = dplyr::case_when(
      indmode == 1 ~ 1,
      TRUE ~ 0
    )
  ) %>%
  
  # Create remaining adult non-response modelling variables
  shes_prepare_adult_nr_data(sc_flag = TRUE) %>%
  
  # Scale the adult weight to mean one for logistic regression
  dplyr::mutate(
    tempwt = shes_adint_wt / mean(shes_adint_wt, na.rm = TRUE)
  )


### 5 - Calculate self-completion non-response weight ----

message("Run adult self-completion non-response model")

# Select and fit the self-completion logistic regression model and convert the
# predicted probabilities into an inverse probability non-response adjustment
adult_nr <- logit %>%
  shes_run_nr_weight(
    outcome = "sc_completed",
    keep_vars = c("hbcode", "agesex", "xadnum", "simdq"),
    candidate_vars = c(config$adult_candidate_vars, "indmode"),
    weight_name = "w5sc",
    add_var = c(
      "tempwt",
      "agesex",
      "pserial",
      "shes_adint_wt"
    ),
    script_name = "adult_sc"
  )


### 6 - Create pre-calibration weight ----

message("Create adult self-completion pre-calibration weight")

# Attach the non-response adjustment to the full modelling population, trim
# the adjustment and combine it with the calibrated main adult weight
adult <- logit %>%
  dplyr::left_join(
    adult_nr$data %>%
      dplyr::select(pserial, w5sc),
    by = "pserial"
  ) %>%
  dplyr::mutate(
    
    # Limit extreme non-response adjustments to a maximum of four
    w5sc = pmin(w5sc, 4),
    
    # Combine the adult weight with the self-completion non-response adjustment
    w5sca = shes_adint_wt * w5sc
  ) %>%
  
  # Only completed self-completion respondents contribute to calibration
  dplyr::filter(sc_completed == 1)

# Create the health board calibration grouping and scale the pre-calibration
# weight to the configured adult population total
adult <- adult %>%
  shes_create_hh2() %>%
  shes_apply_hh2_labels() %>%
  dplyr::mutate(
    preweight = config$adult_population * w5sca /
      sum(w5sca, na.rm = TRUE)
  )


### 7 - Export pre-calibration data to Amorphic ----

# Export the pre-calibration dataset where an Amorphic target environment has
# been specified in the configuration
if (config$amorphic_export %in% c("staging", "production")) {
  
  message("Export adult self-completion pre-calibration data to Amorphic")
  
  shes_write_amorphic_data(
    data = adult,
    target_env = config$amorphic_export,
    target_domain = "ocs2",
    target_dataset = paste0(
      "shes",
      config$short_year,
      "_adults_precalib_sc_",
      config$version
    )
  )
}


### 8 - Calibrate adult self-completion weight ----

message("Calibrate adult self-completion weight")

# Calibrate the pre-calibration weight to the configured adult population
# totals using the standard adult calibration model
result <- adult %>%
  shes_run_calibration(
    totals = totals,
    ids = ~pserial,
    model = config$adult_calibration_model,
    bounds = c(-Inf, Inf),
    weight_name = "shes_adintsc_wt",
    population_total = config$adult_population,
    calfun = "linear"
  )


### 9 - Export final adult self-completion weights ----

message("Export adult self-completion weights")

# Retain the variables required in the final calibrated output and standardise
# the dataset for export
df <- result$data %>%
  shes_prepare_for_export(vars = config$adult_calibration_model)

# Export the final calibrated adult self-completion weights
readr::write_csv(
  df,
  file.path(config$output_folder, "SHeSadintsc.csv")
)

message("04a_adult_self_completion_weights.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())