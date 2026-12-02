# =============================================================
# setup.R
# Loads all data required libraries and functions for the
# SHeS single-year weighting process
# =============================================================

# 1 - Load packages ----

library(tidyverse)
library(here)
library(haven)
library(survey)
library(janitor)
library(car)
library(ReGenesees)
library(data.table)
library(sgplot)

# 2 - Load functions from functions folder of SHeS single-year weighting RAP ----

walk(list.files(here("functions"), pattern = "\\.R$", full.names = TRUE), 
     source)

# 3 - Load config file from code folder of SHeS single-year weighting RAP ----

source(here('scripts', "config.R"))

# 4 - Create folders ----

folders <- paste0(here("output"))

walk(folders, ~ if(!file.exists(.x)) dir.create(.x, recursive = TRUE))

output_dir <- if (!is.null(config$version) && nzchar(config$version)) {
  config$output_folder
} else {
  config$output_folder
}

dir.create(
  output_dir,
  recursive = TRUE,
  showWarnings = FALSE
)


