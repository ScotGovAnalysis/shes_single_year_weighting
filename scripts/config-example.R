# SHeS Weighting RAP Configuration Example -----

# This file provides an example of the configuration required to run the
# SHeS single-year weighting RAP.
#
# Copy this file to config.R and replace values marked TO UPDATE with the
# values required for the survey year being processed.
#
# Values shown below are examples only and should not be used for production
# weighting unless checked for the relevant survey year.


config <- list()


# Survey year - TO UPDATE -----

# Specify the four-digit survey year being processed
config$survey_year <- 20XX


# Amorphic export - TO UPDATE ----

# Specify which Amorphic environment outputs should be exported to.
# Use "none", "staging" or "production".
config$amorphic_export <- "none"


# Optional suffix - TO UPDATE ----

# Usually use v1 for the first production run. Increase the version number
# where weights need to be rerun and previous outputs retained.
config$version <- "v1"


# Output folder and file names ----

config$output_folder <- here::here("output", config$version)

# Create values used in final variable and file names
config$wt_date <- gsub("-", "", Sys.Date())
config$short_year <- substr(config$survey_year, 3, 4)

config$output_name_hh <- paste0(
  "Final_HH_Weights - SHeS ", config$survey_year,
  " - single year - ", config$wt_date, ".csv"
)

config$output_name_ind <- paste0(
  "Final_IND_Weights - SHeS ", config$survey_year,
  " - single year - ", config$wt_date, ".csv"
)


# File paths - TO UPDATE ----

# Root path containing centralised survey and weighting files
config$datashare_path <- "<PATH>"

# Folder containing files for the survey year being processed
config$datashare_folder_path <- "<PATH>"

# Previous weights - TO UPDATE ----

# Final individual weights from the preceding survey year
config$prev1_wt <- "<PATH>"

# Final individual weights from two survey years previously
config$prev2_wt <- "<PATH>"


# Input files - TO UPDATE ----

# Individual respondent dataset supplied for the survey year
config$individual_file <- "<PATH>"

# Responding household dataset supplied for the survey year
config$household_file <- "<PATH>"


# All sampled households and response outcomes
config$sample_response_file <- "<PATH>"

# Adult self-completion dataset, where required for the survey year
config$adult_sc_file <- "<PATH>"

# Postcode Address File data used for selection and design weights
config$paf_file <- "<PATH>"

# Data zone lookup
config$dz_lookup_file <- "<PATH>"

# Urban rural classification lookup
config$ur_lookup_file <- "<PATH>"


# Population totals - TO UPDATE ----

# Replace with the agreed population estimates for the survey year
config$household_population <- XXXXXXX
config$adult_population <- XXXXXX
config$child_population <- XXXXXX


# Calibration totals files - TO UPDATE ----

config$household_totals_file <- "<PATH>"

config$adult_totals_file <- "<PATH>"

config$bio_adult_totals_file <- "<PATH>"

config$vera_totals_file <- "<PATH>"

config$child_totals_file <- "<PATH>"

config$child_main_totals_file <- "<PATH>"


# Response codes ----

# Survey outcome codes treated as responding households
config$responding_outcomes <- c(110, 214)


# Adult interview weights - TO UPDATE ----

# Binary response outcome used in the adult non-response model
config$adult_outcome <- "outcp"

# Variables which must remain in the adult non-response model
config$adult_keep_vars <- c(
  "hbcode", 
  "agesex", 
  "xadnum",
  "simd15"
  )

# Variables considered during adult non-response model selection
config$adult_candidate_vars <- c(
  "mcohab",
  "urban",
  "eattog",
  "zownrent",
  "zcar",
  "passm",
  "znhactiv"
)


# Biomod adult weights - TO UPDATE ----

# Binary response outcome used in the Biomod adult non-response model
config$bio_adult_outcome <- "outcbio"

# Variables which must remain in the Biomod non-response model
config$bio_adult_keep_vars <- c(
  "agesex1",
  "xadnum",
  "region",
  "simd15"
)

# Variables considered during Biomod non-response model selection
config$bio_adult_candidate_vars <- c(
  "eattog",
  'zownrent',
  'passm',
  'mcohab',
  "zcar",
  'urban',
  'xgenhelf',
  'zgarden', 
  'zlongill',
  'xqual',
  "znhactiv",
  'zactphy', 
  'zeverbp',
  'zsmokenow',
  "zdrink",
  'xnatteeth',
  "zretired",
  'zsick',
  "abarr5",
  'zwork',
  'zhousewrk'
)


# Calibration models ----

# Calibration models are unlikely to change between survey years.
# Only update where a methodological change has been agreed.

config$household_calibration_model <- as.formula(
  ~ total1 +
    total2 +
    total3 +
    total4 +
    total5 +
    total6 +
    total7 +
    total8 +
    total9 +
    total10 +
    total11 +
    total12 +
    total13 +
    total14 +
    m1 +
    m2 +
    m3 +
    f1 +
    f2 +
    f3 +
    m4 +
    m5 +
    m6 +
    m7 +
    m8 +
    m9 +
    m10 +
    f4 +
    f5 +
    f6 +
    f7 +
    f8 +
    f9 +
    f10 +
    simdq1tot +
    simdq2tot +
    simdq3tot +
    simdq4tot +
    simdq5tot - 1
)

config$adult_calibration_model <- as.formula(~ hh2 + agesex - 1)

config$biomod_household_calibration_model <- as.formula(
  ~ total1 +
    total2 +
    total3 +
    total4 +
    total5 +
    total6 +
    total7 +
    total8 +
    total9 +
    total10 +
    total11 +
    total12 +
    total13 +
    total14 +
    m1 +
    m2 +
    m3 +
    f1 +
    f2 +
    f3 +
    m4 +
    m5 +
    m6 +
    m7 +
    m8 +
    m9 +
    m10 +
    f4 +
    f5 +
    f6 +
    f7 +
    f8 +
    f9 +
    f10 +
    simdq1tot +
    simdq2tot +
    simdq3tot +
    simdq4tot +
    simdq5tot - 1
)

config$bio_adult_calibration_model <- as.formula(~ hh3 + agesex1 - 1)

config$version_a_calibration_model <- as.formula(
  ~ hb_vera + agesex - 1
)

config$main_child_calibration_model <- as.formula(
  ~ hlthbrdva + agesex - 1
)

config$child_calibration_model <- as.formula(
  ~ hb_child + agesex - 1
)


# Dwelling corrections ----

# Manual corrections can be supplied where an incorrect number of dwellings
# or households has been identified and verified.
#
# Name each list element using "y" followed by the four-digit survey year.
# Use NA where only one of nofdu or nofhh requires correction.
config$dwelling_recodes <- list(
  y20XX = tibble::tribble(
    ~serial_n, ~nofdu, ~nofhh,
  )
)


# Age imputations ----

# Survey-year-specific ages can be supplied where an age has been manually
# derived in SAS. This is to ensure the R output matches the SAS output.
#
# Configured ages take priority over the automated age imputation rules.
config$age_imputations <- list(
  y20XX = tibble::tribble(
    ~pserial,   ~age,
  )
)


# Non-binary reassignment ----

# Survey-year-specific sex recodes are applied to match SAS 
# before any outstanding
# non-binary records are randomly reassigned for calibration.
#
# Sex is coded:
# 1 = male
# 2 = female
config$nonbinary <- list(
  y20XX = tibble::tribble(
    ~pserial,   ~sex,
  )
)