# Biomod design weights -----

# clear environment
rm(list=ls())

### 0 - Setup ----

# Run setup script which loads all required packages and functions and 
# executes the config.R script.

source(here::here("scripts", "00_setup.R"))

# Add message to inform user about progress
message("Execute 05_biomod_design_weights")


# Load data -----

# Add message to inform user about progress
message("Import data")

main_data <- shes_load_input_file(here('output', config$version, 'main_data.csv'))

totals <- shes_load_input_file(config$household_totals_file)

# Create design weights -----

# Add message to inform user about progress
message("Prepare data")

biomod <- main_data %>%
  
  dplyr::filter(samptype %in% c(1:3)) %>%
  
  # create nofhh and nofdu as not provided in 2022
  {if (config$survey_year == 2022) {
    mutate(.,
           nofhh = 1,
           nofdu = 1)
  } else {.}
  } %>%
  
  mutate(nofhh = case_when(
    nofhh %in% c(0, -1) | is.na(nofhh) ~ 1,
    TRUE ~ nofhh
  ),
  
  nofdu = case_when(
    nofdu %in% c(0, -1) | is.na(nofdu) ~ 1,
    TRUE ~ nofdu
  )
  )

# Create biomod age-sex totals -----

biomod <- biomod %>%  shes_create_hh_agesex_totals()

# Create hh dataset -----

biomod <- biomod %>% shes_create_household_dataset()


# Create health board totals -----

biomod <- biomod %>% shes_create_hb_totals()

biomod <- biomod %>%
  mutate(nofdu = case_when(
    serial_n == 18007213 ~ 1,
    TRUE ~ nofdu
  ))

# Create dwelling weights -----

biomod <- biomod %>% shes_create_dwelling_weights()

# add SIMD and selection weights back in ----
biomod <- biomod %>% 
  dplyr::left_join(
    main_data %>%
      dplyr::select(serial_n, w1, starts_with('simd')) %>%
      dplyr::distinct(),
    by = "serial_n"
  )


biomod <- biomod %>% shes_create_simd_totals()

# Create preweight -----

biomod <- biomod %>% 
  shes_create_hh_preweight(population = config$household_population)

message("Export pre-calibrated weights to amorphic")

if(config$amorphic_export %in% c('staging', 'production')){
  shes_write_amorphic_data(
    data = biomod,
    target_env = config$amorphic_export,
    target_domain = "ocs2",
    target_dataset = paste0('shes', config$short_year, "_biodesignwt_precalib_", config$version),
  )
}


# Calibrate -----

# Add message to inform user about progress
message("Calibrate weights")

result <-  biomod %>% 
  shes_run_calibration(
    totals = totals,
    ids = ~serial_n,
    model = config$biomod_household_calibration_model,
    bounds = c(-Inf, Inf),
    weight_name = "shes_hh2_wt",
    population_total = config$household_population,
    calfun = 'raking'
  )

# Checking


# Save output -----

# Add message to inform user about progress
message("Export weights")

df <- result$data %>% 
  shes_prepare_for_export(vars = config$biomod_household_calibration_model)

write_csv(df, file.path(config$output_folder, 'SHeShh2.csv'))

# Completion message -----

message("05_biomod_design_weights.R completed successfully")


### END OF SCRIPT ####

# clear environment
rm(list=ls())

