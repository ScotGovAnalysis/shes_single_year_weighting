#########################################################################
# Name of file - 01_import_and_prepare_data.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Imports the source survey, sample, geography and sampling
# frame data and prepares the variables required by the weighting pipeline.
#
# Outputs - Prepared sample, household and individual CSV files used by
# subsequent weighting scripts.
#########################################################################


### 0 - Setup ----

# Clear environment
rm(list = ls())

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 01_import_and_prepare_data script")


### 1 - Import data ----

message("Import data")

# Import survey, sample, geography and sampling frame data
household <- shes_load_input_file(config$household_file)
individual <- shes_load_input_file(config$individual_file)
sample <- shes_load_input_file(config$sample_response_file)
dz_lookup <- shes_load_input_file(config$dz_lookup_file)
ur_lookup <- shes_load_input_file(config$ur_lookup_file)

paf <- shes_load_input_file(config$paf_file) %>%
  mutate(la_code = as.numeric(la_code))


### 2 - Prepare geography lookups ----

# Standardise urban rural variable names to those used in the weighting process
ur_lookup <- ur_lookup %>%
  dplyr::rename(
    dz11 = datazone,
    dz11_urbrur2020 = ur6fold,
    dz11_urbrur2020_8fold = ur8fold
  ) %>%
  dplyr::select(
    -dplyr::any_of(c("ur2fold", "ur3fold"))
  )

# Add updated urban rural classifications to the data zone lookup
dz_lookup <- dz_lookup %>%
  dplyr::left_join(
    ur_lookup %>%  select(-any_of(names(ur_lookup)[
      names(ur_lookup) %in% names(dz_lookup)]), dz11),
    by = c("dz11")
  )

# Optional: export updated data zone lookup for use in SAS
# haven::write_sas(
#   dz_lookup,
#   paste0(config$sas_path, "dz11_info_", config$survey_year, ".sas7bdat")
# )


### 3 - Prepare sample data ----

# Create numeric household and Health Board identifiers
sample <- sample %>%
  dplyr::mutate(
    serial_n = as.numeric(chhseriala),
    newhbcode = as.numeric(substr(healthbo, 8, 9))
  ) %>%
  dplyr::rename(datazone = datazone2011) %>%
  dplyr::select(-chhseriala)


### 4 - Prepare household data ----

# Standardise identifiers and variable names required by the weighting scripts
household <- household %>%
  dplyr::mutate(
    serial_n = as.numeric(chhseriala),
    pserial = as.numeric(cpseriala),
    newhbcode = as.numeric(substr(healthbo, 8, 9))
  ) %>%
  dplyr::select(-chhseriala) %>%
  dplyr::rename(
    age = dplyr::any_of("ageof"),
    sex = dplyr::any_of(c("finalsex22", "sex22")),
    ownorent = dplyr::any_of("ownrnt08"),
    stype = dplyr::any_of("stype12")
  ) %>%
  
  # rederive pserial in 2022 as data is corrupt 
  {if (config$survey_year == 2022) {
      dplyr::mutate(., pserial = as.numeric(
        paste0(serial_n, pers_num)))
    } else {.}
  } %>%
  shes_impute_missing_ages() %>%
  # Identify records originating from the household dataset
  dplyr::mutate(hh = 1)


### 5 - Prepare individual data ----

# Create identifiers and remove household variables duplicated in the individual data
individual <- individual %>%
  dplyr::mutate(
    pserial = as.numeric(cpseriala),
    serial_n = as.numeric(chhseriala)
  ) %>%
  dplyr::rename(
    econac12_ind = dplyr::any_of('econac12')
  ) %>%
  dplyr::select(
    -cpseriala,
    -chhseriala,
    -dplyr::any_of(
      c(
        "car12", "couple", "eattog", "iout", "nofad", "nofch",
        "nofinf", "passm"
      )
    )
  ) %>%
  # Identify records originating from the individual dataset
  dplyr::mutate(ind = 1)


### 6 - Add geography to sample data ----

# Add data zone classifications and geographic identifiers
sample <- sample %>%
  dplyr::left_join(
    dz_lookup %>%
      dplyr::select(
        dplyr::any_of(c(
          "dz11",
          "dz11_urbrur2016",
          "dz11_urbrur2016_8fold",
          "dz11_urbrur2020",
          "dz11_urbrur2020_8fold",
          "simd16_rank",
          "simd20rank",
          "laa",
          "la_scode",
          "shes_cluster"
        ))
      ),
    by = c("datazone" = "dz11")
  )

# Add local authority code from the PAF
sample <- sample %>%
  dplyr::left_join(
    paf %>%
      dplyr::transmute(
        dz11 = datazone,
        la_code
      ) %>%
      unique(),
    by = c("datazone" = "dz11")
  )


### 7 - Export prepared data ----

message("Export prepared data")

write_csv(sample, file.path(config$output_folder, "sample.csv"))
write_csv(household, file.path(config$output_folder, "household.csv"))
write_csv(individual, file.path(config$output_folder, "individual.csv"))
write_rds(paf, file.path(config$output_folder, "paf.rds"))


message("01_import_and_prepare_data.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())
