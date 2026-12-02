#########################################################################
# Name of file - 08_main_sample_child_weights.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Creates weights for children in the main sample by
# applying within household selection adjustments and calibrating
# responding children to population totals.
#
# Outputs - CSV file containing calibrated main sample child weights.
#########################################################################

# Main sample child weights -----

### 0 - Setup ----

# Clear environment
rm(list = ls())

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 08_main_sample_child_weights script")


### 1 - Import data ----

message("Import data")

# Import Biomod household weights, prepared survey data and child calibration totals
hh2 <- shes_load_input_file(file.path(config$output_folder, "SHeShh2.csv"))

main_data <- shes_load_input_file(file.path(config$output_folder, "main_data.csv"))
totals <- shes_load_input_file(config$child_main_totals_file)


### 2 - Prepare main sample child data ----

message("Prepare main sample child data")

# Restrict to responding children in the main sample and add household weights
childmain <- main_data %>%
  dplyr::filter(
    sample < 3,
    age < 16,
    iout %in% c(11, 21)
  ) %>%
  dplyr::left_join(
    hh2 %>% select(-any_of(names(hh2)[
      names(hh2) %in% names(main_data)]), serial_n),
    by = "serial_n"
  )


### 3 - Create child calibration variables ----

# Combine Health Boards with fewer than 100 responding children
hb_counts <- childmain %>%
  dplyr::count(hbcode)

childmain <- childmain %>%
  dplyr::left_join(
    hb_counts,
    by = "hbcode"
  ) %>%
  dplyr::mutate(
    hlthbrdva = dplyr::if_else(n >= 100, hbcode, 91)
  ) %>%
  
  # change hb recoding for 2022
  {if (config$survey_year == 2022) {
    dplyr::mutate(.,  hlthbrdva = if_else(
      !hbcode %in% c(7, 10), 91, hbcode
    ))
  } else {.}
  } %>%
  
  dplyr::select(-n) %>%
  shes_create_agesex(age_col = age) %>%
  shes_apply_hh2_labels(var = hlthbrdva)


### 4 - Create child entry weight ----

# Adjust for the child's probability of selection within the household
childmain <- childmain %>%
  dplyr::mutate(
    cselwt_untrim = pmax(1, chnum / 2),
    cvw4 = pmin(cselwt_untrim, 3),
    prechildmainwt = w3a * cvw4,
    preweight = config$child_population *
      prechildmainwt / sum(prechildmainwt, na.rm = TRUE)
  ) %>%
  dplyr::filter(!is.na(w3a))

# Report the Health Board groupings used in calibration
print(paste0(
  "Health Board groupings for main child calibration: ",
  paste(unique(childmain$hlthbrdva), collapse = ", ")
))


### 5 - Calibrate main sample child weights ----

message("Export pre-calibrated weights to amorphic")

if(config$amorphic_export %in% c('staging', 'production')){
  shes_write_amorphic_data(
    data = childmain,
    target_env = config$amorphic_export,
    target_domain = "ocs2",
    target_dataset = paste0('shes', config$short_year, "_mainchildwt_precalib_", config$version),
  )
}


message("Calibrate main sample child weights")

# Calibrate responding children to child population totals
result <- childmain %>%
  shes_run_calibration(
    totals = totals,
    ids = ~pserial,
    model = config$main_child_calibration_model,
    bounds = c(-Inf, Inf),
    weight_name = "shes_cmain_wt",
    population_total = config$child_population,
    calfun = "linear"
  )


### 6 - Export main sample child weights ----

message("Export main sample child weights")

# Retain identifiers, calibration variables and main sample child weights
df <- result$data %>%
  shes_prepare_for_export(
    vars = config$main_child_calibration_model
  )

write_csv(df, file.path(config$output_folder, "SHeScmain.csv"))

message("08_main_sample_child_weights.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())
