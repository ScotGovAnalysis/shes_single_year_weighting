#########################################################################
# Name of file - shes_single_year_weighting.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Calls all scripts needed to produce the 
# SHeS single-year weights. 
#
#########################################################################


### 1 - Import and prepare data ----

source(here::here("scripts", "01_import_and_prepare_data.R"))


### 2 - Design weights ----

source(here::here("scripts", "02_design_weights.R"))


### 3 - Household weights ----

source(here::here("scripts", "03_household_weights.R"))


### 4 - Adult weights ----

source(here::here("scripts", "04_adult_weights.R"))


### 4a - Adult self-completion weights ----

# The following code checks if the survey year is 2023. If so, then the 
# adult self-completion weight gets produced
# Note: This was a one-off weight that was only required in 2023
source(here::here("scripts", "config.R"))
if(config$survey_year == 2023){
  source(here::here("scripts", "04a_adult_self_completion_weights.R"))
}


### 5 - Biomod household weight ----

source(here::here("scripts", "05_biomod_household_weights.R"))


### 6 - Biomod adult weights ----

source(here::here("scripts", "06_biomod_adult_weights.R"))


### 6a - Biophy weights ----

# The following code checks if the survey year is 2022. If so, then the 
# biophy weight gets produced
# Note: This was a one-off weight that was only required in 2022
source(here::here("scripts", "config.R"))
if(config$survey_year == 2022){
  source(here::here("scripts", "06a_biophy_weights.R"))
}

### 7 - Version A weights ----

source(here::here("scripts", "07_version_a_weights.R"))


### 8 - Main sample child weights ----

source(here::here("scripts", "08_main_sample_child_weights.R"))


### 9 - All child weights ----

source(here::here("scripts", "09_all_child_weights.R"))


### 10 - Child version a weights ----

source(here::here("scripts", "10_child_version_a_weights.R"))


### 11 - Collate weights ----

source(here::here("scripts", "11_collate_weights.R"))


### 12 - Compare to historic weights ----

source(here::here("scripts", "12_compare_to_historic_weights.R"))

