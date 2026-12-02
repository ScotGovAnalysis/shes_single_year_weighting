#########################################################################
# Name of file - 07_version_a_weights.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Creates Version A adult weights by restricting the adult
# sample to Version A respondents and calibrating to population totals.
#
# Outputs - CSV file containing calibrated Version A adult weights.
#########################################################################

# Version A weights -----

### 0 - Setup ----

# Clear environment
rm(list = ls())

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 07_version_a_weights script")


### 1 - Import data ----

message("Import data")

# Import Biomod household weights, adult weights and Version A calibration totals
hh2 <- shes_load_input_file(file.path(config$output_folder, "SHeShh2.csv"))
adint <- shes_load_input_file(file.path(config$output_folder, "SHeSadint.csv"))
totals <- shes_load_input_file(config$vera_totals_file)


### 2 - Prepare Version A data ----

message("Prepare Version A data")

# Restrict to Version A adults and add the Biomod household weight
vera <- adint %>%
  dplyr::filter(stype == 1) %>%
  dplyr::left_join(
    hh2 %>%
      dplyr::select(serial_n, shes_hh2_wt),
    by = "serial_n"
  ) %>%
  dplyr::mutate(
    preweight = config$adult_population *
      w5a / sum(w5a, na.rm = TRUE),
    hb_vera = hbcode
  ) %>%
  shes_apply_hh2_labels(var = hb_vera)

# Check that Health Board sample sizes are sufficient for calibration
if (any(
  vera %>%
  dplyr::count(hb_vera) %>%
  dplyr::pull(n) < 40
)) {
  stop(
    "Some Health Boards have fewer than 40 observations. ",
    "Consider combining Health Boards."
  )
} else {
  message("At least 40 observations in each Health Board. Continuing...")
}


### 3 - Calibrate Version A weights ----

message("Export pre-calibrated weights to amorphic")

if(config$amorphic_export %in% c('staging', 'production')){
  shes_write_amorphic_data(
    data = vera,
    target_env = config$amorphic_export,
    target_domain = "ocs2",
    target_dataset = paste0('shes', config$short_year, "_vera_precalib_", config$version),
  )
}


message("Calibrate Version A weights")

# Calibrate Version A adults to population totals
result <- vera %>%
  shes_run_calibration(
    totals = totals,
    ids = ~pserial,
    model = config$version_a_calibration_model,
    bounds = c(-Inf, Inf),
    weight_name = "shes_vera_wt",
    population_total = config$adult_population,
    calfun = "linear"
  )


### 4 - Export Version A weights ----

message("Export Version A weights")

# Retain identifiers, calibration variables and Version A weights
df <- result$data %>%
  shes_prepare_for_export(
    vars = config$version_a_calibration_model
  )

write_csv(df, file.path(config$output_folder, "SHeSvera.csv"))

message("07_version_a_weights.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())
