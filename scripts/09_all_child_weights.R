#########################################################################
# Name of file - 09_all_child_weights.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Creates weights for the full child sample by applying
# dwelling and within household selection adjustments and calibrating
# responding children to population totals.
#
# Outputs - CSV file containing calibrated all child weights.
#########################################################################

# All child weights -----

### 0 - Setup ----

# Clear environment
rm(list = ls())

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 09_all_child_weights script")


### 1 - Import data ----

message("Import data")

# Import prepared survey data, sampling frame and child calibration totals
sample <- shes_load_input_file(file.path(config$output_folder, "sample.csv"))
main_data <- shes_load_input_file(file.path(config$output_folder, "main_data.csv"))
hh_ind <- shes_load_input_file(file.path(config$output_folder, "hh_ind.csv"))
paf <- shes_load_input_file(file.path(config$output_folder, 'paf.rds'))
totals <- shes_load_input_file(config$child_totals_file)


### 2 - Prepare all child data ----

message("Prepare all child data")

# Calculate design weights for sample types included in the all child weight
# and add household and individual survey information
child <- sample %>%
  dplyr::filter(samptype <= 4) %>%
  shes_create_design_weights(
    paf = paf,
    sampfilter = c(1:4)
  ) %>%
  dplyr::right_join(
    hh_ind %>%
      dplyr::select(
        -dplyr::any_of(
          c(names(hh_ind)[which(names(hh_ind) %in% names(sample))])
        ),
        "pserial",
        "serial_n"
      ),
    by = "serial_n"
  ) %>%
  # Restrict to responding children aged under 16
  dplyr::filter(
    samptype <= 4,
    age < 16,
    !is.na(age),
    iout %in% c(11, 21)
  ) %>%
  
  # create nofhh and nofdu as not provided in 2022
  {if (config$survey_year == 2022) {
    mutate(.,
           nofhh = 1,
           nofdu = 1)
  } else {.}
  } %>%
  
  # Replace invalid household counts before calculating selection weights
  dplyr::mutate(
    nofhh = dplyr::if_else(
      nofhh %in% c(0, -1) | is.na(nofhh),
      1,
      nofhh
    )
  ) %>%
  shes_recode_hb() %>%
  shes_impute_missing_ages()


### 3 - Create child entry weight ----

# Calculate dwelling and within household child selection weights and
# create variables required for calibration
child <- child %>%
  shes_create_dwelling_weights() %>%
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


### 4 - Calibrate all child weights ----

message("Export pre-calibrated weights to amorphic")

if(config$amorphic_export %in% c('staging', 'production')){
  shes_write_amorphic_data(
    data = child,
    target_env = config$amorphic_export,
    target_domain = "ocs2",
    target_dataset = paste0('shes', config$short_year, "_allchildwt_precalib_", config$version),
  )
}


message("Calibrate all child weights")

# Calibrate responding children to child population totals
result <- child %>%
  shes_run_calibration(
    totals = totals,
    ids = ~pserial,
    model = config$child_calibration_model,
    bounds = c(-Inf, Inf),
    weight_name = "shes_child_wt",
    population_total = config$child_population,
    calfun = "linear"
  )


### 5 - Export all child weights ----

message("Export all child weights")

# Retain identifiers, calibration variables and all child weights
df <- result$data %>%
  shes_prepare_for_export(
    vars = config$child_calibration_model
  )

write_csv(df, file.path(config$output_folder, "SHeSchild.csv"))

message("09_all_child_weights.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())
