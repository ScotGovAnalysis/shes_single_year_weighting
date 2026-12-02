#########################################################################
# Name of file - 10_child_version_a_weights.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Creates Version A child weights by applying dwelling and
# within household selection adjustments and calibrating eligible
# children to population totals.
#
# Outputs - CSV file containing calibrated Version A child weights.
#########################################################################

# Child Version A weights -----

### 0 - Setup ----

# Clear environment
rm(list = ls())

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 10_child_version_a_weights script")


### 1 - Import data ----

message("Import data")

# Import prepared survey data, sampling frame and child calibration totals
individual <- shes_load_input_file(file.path(config$output_folder, "individual.csv"))
sample <- shes_load_input_file(file.path(config$output_folder, "sample.csv"))
hh_ind <- shes_load_input_file(file.path(config$output_folder, "hh_ind.csv"))
paf <- shes_load_input_file(file.path(config$output_folder, 'paf.rds'))
totals <- shes_load_input_file(config$child_totals_file)


### 2 - Prepare Version A child data ----

message("Prepare Version A child data")

# Identify children eligible for the Version A child weight
cvaresponse <- individual %>%
  dplyr::filter(
    age %in% c(0:15),
    stype12 %in% c(1, 4)
  )

# Restrict the sample to sample types used for the Version A child weight
cvasample <- sample %>%
  dplyr::filter(!samptype %in% c(2, 5))

# Calculate design weights and combine sample and response information
cva <- cvasample %>%
  shes_create_design_weights(
    paf = paf,
    sampfilter = c(1, 4)
  ) %>%
  dplyr::right_join(
    cvaresponse %>%
      dplyr::select(
        -dplyr::any_of(
          names(cvaresponse)[
            names(cvaresponse) %in% names(cvasample)
          ]
        ),
        serial_n
      ),
    by = "serial_n"
  ) %>%
  
  # create nofhh and nofdu as not provided in 2022
  {if (config$survey_year == 2022) {
    mutate(.,
           nofhh = 1,
           nofdu = 1)
  } else {.}
  } %>%
  
  dplyr::mutate(
    nofdu = dplyr::if_else(is.na(nofdu), 1, nofdu),
    nofhh = dplyr::if_else(is.na(nofhh), 1, nofhh)
  ) %>%
  dplyr::select(-dplyr::any_of("sex")) %>%
  dplyr::left_join(
    hh_ind %>%
      dplyr::select(pserial, sex),
    by = "pserial"
  )


### 3 - Create Version A child entry weight ----

# Calculate dwelling and within household child selection weights
cva <- cva %>%
  shes_create_dwelling_weights() %>%
  dplyr::mutate(
    w3 = dplyr::if_else(w3 <= 0, 1, w3)
  ) %>%
  shes_create_agesex(age_col = age) %>%
  shes_create_child_selection_weights() %>%
  dplyr::mutate(
    preweight = config$child_population *
      prechildwt / sum(prechildwt, na.rm = TRUE)
  ) %>%
  shes_create_hh2() %>%
  shes_apply_hh2_labels() %>%
  dplyr::rename(
    hb_child = hh2
  )


### 4 - Calibrate Version A child weights ----

message("Export pre-calibrated weights to amorphic")

if(config$amorphic_export %in% c('staging', 'production')){
  shes_write_amorphic_data(
    data = hcva,
    target_env = config$amorphic_export,
    target_domain = "ocs2",
    target_dataset = paste0('shes', config$short_year, "_cva_precalib_", config$version),
  )
}


message("Calibrate Version A child weights")

# Calibrate Version A children to child population totals
result <- cva %>%
  shes_run_calibration(
    totals = totals,
    ids = ~pserial,
    model = config$child_calibration_model,
    bounds = c(-Inf, Inf),
    weight_name = "shes_cva_wt",
    population_total = config$child_population,
    calfun = "linear"
  )


### 5 - Export Version A child weights ----

message("Export Version A child weights")

# Retain identifiers, calibration variables and Version A child weights
df <- result$data %>%
  shes_prepare_for_export(
    vars = config$child_calibration_model
  )

write_csv(df, file.path(config$output_folder, "SHeScva.csv"))

message("10_child_version_a_weights.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())
