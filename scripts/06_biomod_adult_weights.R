#########################################################################
# Name of file - 06_biomod_adult_weights.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Creates Biomod adult weights by combining adult, Biomod
# household and selection weights, applying the Biomod non response
# adjustment and calibrating respondents to population totals.
#
# Outputs - CSV file containing calibrated Biomod adult weights.
#########################################################################

# Biomod adult weights -----

### 0 - Setup ----

# Clear environment
rm(list = ls())

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 06_biomod_adult_weights script")


### 1 - Import data ----

message("Import data")

# Import prepared survey data, existing weights, sampling frame and calibration totals
hh2_wt <- shes_load_input_file(file.path(config$output_folder, "SHeShh2.csv"))
adult_wt <- shes_load_input_file(file.path(config$output_folder, "SHeSadint.csv"))
paf <- shes_load_input_file(file.path(config$output_folder, 'paf.rds'))
sample <- shes_load_input_file(file.path(config$output_folder, "sample.csv"))
main_data <- shes_load_input_file(file.path(config$output_folder, "main_data.csv"))
totals <- shes_load_input_file(config$bio_adult_totals_file)


### 2 - Prepare Biomod adult data ----

message("Prepare Biomod adult data")

# Calculate design weights for the core Biomod sample
bio <- sample %>%
  dplyr::filter(samptype == 2) %>%
  shes_create_design_weights(
    paf = paf,
    sampfilter = 2
  )

# Add the Biomod household weight and calculate the additional
# selection adjustment for the core Biomod sample
bio_adult <- main_data %>%
  dplyr::left_join(
    hh2_wt %>%
      dplyr::select(
        -any_of(names(hh2_wt)[names(hh2_wt) %in% names(main_data)]),
        serial_n
      ),
    by = "serial_n"
  ) %>%
  dplyr::filter(samptype == 2) %>%
  dplyr::rename(w6 = shes_hh2_wt) %>%
  dplyr::select(-c(sample_count, paf_count)) %>%
  dplyr::left_join(
    bio %>% dplyr::select(la_code, sample_count, paf_count) %>% unique(),
    by = "la_code"
  ) %>%
  dplyr::mutate(w7 = (paf_count / sample_count) / w1)


# Create variables required for the Biomod non response model
bio_adult <- bio_adult %>%
  shes_recode_hb() %>%
  shes_prepare_biomod_data() %>%
  filter(outcp == 1)

# Combine categories with small sample sizes for the non response model
bio_adult <- bio_adult %>%
  dplyr::mutate(
    agesex1 = dplyr::case_when(
      agesex %in% c("Male4", "Male5") ~ "Male45",
      agesex %in% c("Female4", "Female5") ~ "Female45",
      TRUE ~ agesex
    ),
    region = dplyr::case_when(
      hbcode %in% c(1, 2, 4) ~ 20,
      hbcode %in% c(3, 5) ~ 30,
      hbcode %in% c(8, 11, 12, 14) ~ 40,
      TRUE ~ hbcode
    )
  )


### 3 - Create Biomod model entry weight ----

# Combine adult, Biomod household and selection weights
logit <- bio_adult %>%
  dplyr::left_join(
    adult_wt %>%
      dplyr::select(
        shes_adint_wt,
        pserial,
        w5
      ),
    by = "pserial"
  ) %>%
  dplyr::mutate(
    pre_tempwt = w5 * w6 * w7,
    tempwt = pre_tempwt / mean(pre_tempwt, na.rm = TRUE)
  )


### 4 - Create Biomod non response weights ----

if (config$survey_year == 2022) {
  
  message("Apply exceptional 2022 Biomod weighting methodology")
  
  # The Biomod non response model was not fitted in 2022.
  # Use the scaled model entry weight directly as w8.
  bio_adult2 <- logit %>%
    dplyr::filter(outcp == 1) %>%
    dplyr::mutate(
      w8 = tempwt
    )
  
} else {
  
  message("Run Biomod non response model")
  
  # Model Biomod response and create the inverse probability adjustment
  adult_nr <- logit %>%
    shes_run_nr_weight(
      outcome = config$bio_adult_outcome,
      keep_vars = config$bio_adult_keep_vars,
      candidate_vars = config$bio_adult_candidate_vars,
      weight_name = "w8",
      add_var = c(
        "tempwt",
        "pserial",
        "pre_tempwt"
      ),
      script_name = 'bio_adult'
    )
  
  # Retain Biomod respondents and add their non response adjustment
  bio_adult2 <- bio_adult %>%
    dplyr::left_join(
      adult_nr$data %>%
        dplyr::select(
          pserial,
          w8,
          tempwt,
          pre_tempwt
        ),
      by = "pserial"
    ) %>%
    dplyr::filter(.data[[config$bio_adult_outcome]] == 1)
}

# Trim the non response weight at the 99th percentile
w8_cap <- quantile(
  bio_adult2$w8,
  probs = 0.99,
  type = 1,
  na.rm = TRUE
)

# Create the weight entering Biomod adult calibration
bio_adult2 <- bio_adult2 %>%
  dplyr::mutate(
    w8 = pmin(w8, w8_cap),
    w9 = if (config$survey_year == 2022) {
      w8
    } else {
      w8 * pre_tempwt
    }
  )


### 5 - Create Biomod calibration weight ----

# Scale the entry weight to the adult population and create calibration variables
bio_adult2 <- bio_adult2 %>%
  dplyr::mutate(
    preweight = config$adult_population *
      w9 / sum(w9, na.rm = TRUE)
  ) %>%
  shes_create_hh2() %>%
  shes_apply_hh2_labels()

# Combine Health Boards with small Biomod sample sizes for calibration
bio_adult2 <- bio_adult2 %>%
  dplyr::mutate(
    hh3 = dplyr::case_when(
      hbcode %in% c(6, 7, 9, 10) ~ hbcode,
      TRUE ~ 91
    )
  ) %>%
  shes_apply_hh2_labels(var = hh3)


### 6 - Calibrate Biomod adult weights ----

message("Export pre-calibrated weights to amorphic")

if(config$amorphic_export %in% c('staging', 'production')){
  shes_write_amorphic_data(
    data = bio_adult2,
    target_env = config$amorphic_export,
    target_domain = "ocs2",
    target_dataset = paste0('shes', config$short_year, "_bioadultwt_precalib_", config$version),
  )
}


message("Calibrate Biomod adult weights")

# Calibrate Biomod respondents to adult population totals
result <- bio_adult2 %>%
  shes_run_calibration(
    totals = totals,
    ids = ~pserial,
    model = config$bio_adult_calibration_model,
    bounds = c(-Inf, Inf),
    weight_name = "shes_bio_wt",
    population_total = config$adult_population,
    calfun = "linear"
  )


### 7 - Export Biomod adult weights ----

message("Export Biomod adult weights")

# Retain identifiers, calibration variables and Biomod adult weights
df <- result$data %>%
  shes_prepare_for_export(
    vars = config$bio_adult_calibration_model
  )

write_csv(df, file.path(config$output_folder, "SHeSbio.csv"))

message("06_biomod_adult_weights.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())
