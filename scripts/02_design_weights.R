#########################################################################
# Name of file - 02_design_weights.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Creates survey design weights and combines sample,
# household and individual data. Derives household reference person
# variables required by subsequent weighting stages.
#
# Outputs - Prepared main survey and combined household and individual
# CSV files used by subsequent weighting scripts.
#########################################################################

# Design weights -----

### 0 - Setup ----

# Clear environment
rm(list = ls())

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 02_design_weights script")


### 1 - Import data ----

message("Import data")

# Import prepared survey data and the sampling frame
sample <- shes_load_input_file(file.path(config$output_folder, "sample.csv"))
individual <- shes_load_input_file(file.path(config$output_folder, "individual.csv"))
household <- shes_load_input_file(file.path(config$output_folder, "household.csv"))
paf <- shes_load_input_file(file.path(config$output_folder, 'paf.rds'))


### 2 - Create design weights ----

message("Create design weights")

# Restrict to sample types included in the adult weighting and calculate
# selection weights within local authority
sample <- sample %>%
  dplyr::filter(samptype %in% c(1, 2, 3, 5)) %>%
  shes_create_design_weights(
    paf = paf,
    sampfilter = c(1, 2, 3, 5)
  )

# Add SIMD measures and identify responding addresses
sample <- sample %>%
  shes_create_simd() %>%
  dplyr::mutate(
    responding_sample = dplyr::if_else(
      outcome %in% config$responding_outcomes,
      1,
      0
    )
  )

# Create scaled design weight for responding addresses
sample_size <- nrow(sample)

resp_sample <- sample %>%
  dplyr::filter(outcome %in% config$responding_outcomes) %>%
  dplyr::mutate(
    w1_sq = w1 ^ 2,
    w1_sc = w1 / mean(w1, na.rm = TRUE)
  )


### 3 - Combine household and individual data ----

# Add individual level variables to the household data, excluding variables
# already present in the household file
hh_ind <- household %>%
  dplyr::left_join(
    individual %>%
      dplyr::select(
        -dplyr::any_of(
          c(names(individual)[which(names(individual) %in% names(household))])
        ),
        "pserial",
        "serial_n"
      ),
    by = c("pserial", "serial_n")
  ) %>%
    shes_nonbinary_reassignment() 


### 4 - Combine sample and response data ----

# Add sample, geography and design weight information to individual records
main_data <- sample %>%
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
  )

### 5 - Create household reference person variables ----

# Derive economic activity and tenure measures from the household
# reference person for use in subsequent weighting models
hrp <- main_data %>%
  dplyr::filter(
    samptype %in% c(1, 2, 3, 5),
    hrpid == 1
  ) %>%
  dplyr::mutate(
    znhactiv = dplyr::if_else(
      hwrkemp == 1 |
        hgvtschm == 1 |
        hselfemp == 1 |
        hwrkfam == 1 |
        hothwrk == 1,
      1,
      0
    ),
    simple_tenure = dplyr::case_when(
      ownorent %in% c(1, 2, 3) ~ 1,
      ownorent %in% c(4, 5) ~ 2,
      TRUE ~ -1
    ),
    outten = dplyr::case_when(
      ownorent == 2 ~ 1,
      ownorent %in% c(1, 3) ~ 2,
      ownorent %in% c(4, 5) & landlord %in% c(1, 2) ~ 3,
      ownorent %in% c(4, 5) & landlord > 2 & landlord <= 7 ~ 4,
      ownorent %in% c(4, 5) ~ 5,
      TRUE ~ -1
    )
  ) %>%
  dplyr::select(
    serial_n,
    znhactiv,
    outten,
    simple_tenure
  )

# Apply household reference person measures to all individuals in the household
main_data <- main_data %>%
  dplyr::filter(samptype %in% c(1, 2, 3, 5)) %>%
  dplyr::left_join(
    hrp,
    by = "serial_n"
  )


### 6 - Export prepared data ----

message("Export prepared data")

write_csv(main_data, file.path(config$output_folder, "main_data.csv"))
write_csv(hh_ind, file.path(config$output_folder, "hh_ind.csv"))

message("02_design_weights.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())
