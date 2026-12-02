#########################################################################
# Name of file - 11_collate_weights.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Imports the calibrated single year weight files and
# collates them into final household and individual weight datasets.
#
# Outputs - Two CSV files containing the final household and individual
# weights attached to the appropriate survey identifiers.
#########################################################################


### 0 - Setup ----

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 11_collate_weights script")

### 1 - Import weight files ----

message("Import weight files")

# Identify all calibrated weight outputs
files <- list.files(
  config$output_folder,
  pattern = "^SHeS.*\\.csv$",
  full.names = TRUE
)

# Import weight files and name each list element from its weight type
data <- files |>
  setNames(
    basename(files) |>
      sub("^SHeS", "", x = _) |>
      sub("\\.csv$", "", x = _)
  ) |>
  lapply(
    readr::read_csv,
    show_col_types = FALSE
  )

# Retain the relevant identifier and final weight from each dataset
data <- purrr::imap(
  data,
  ~ .x %>%
    dplyr::select(
      dplyr::all_of(
        if (.y %in% c("hh", "hh2")) "serial_n" else "pserial"
      ),
      dplyr::all_of(
        paste0(
          "shes_",
          .y,
          if (.y %in% c("hh", "hh2")) "_wt" else "_wt_sc"
        )
      )
    )
)


### 2 - Collate household weights ----

# Combine household weights by household identifier and standardise to mean one
hh_wts <- data %>%
  purrr::keep(~ "serial_n" %in% names(.x)) %>%
  purrr::reduce(
    dplyr::full_join,
    by = "serial_n"
  ) %>%
  dplyr::mutate(
    !!paste0("hh", config$short_year, "wt") :=
      shes_hh_wt / mean(shes_hh_wt, na.rm = TRUE),
    !!paste0("hh", config$short_year, "wt_NOBOOST") :=
      shes_hh2_wt / mean(shes_hh2_wt, na.rm = TRUE)
  ) %>%
  dplyr::select(
    chhseriala = serial_n,
    !!paste0("hh", config$short_year, "wt"),
    !!paste0("hh", config$short_year, "wt_NOBOOST")
  ) %>%
  dplyr::arrange(chhseriala)


### 3 - Collate individual weights ----

# Combine person level weights by individual identifier and rename to
# the standard year specific output variable names
ind_wts <- data %>%
  purrr::keep(~ "pserial" %in% names(.x)) %>%
  purrr::reduce(
    dplyr::full_join,
    by = "pserial"
  ) %>%
  dplyr::select(
    pserial,
    !!paste0("int", config$short_year, "wt") :=
      dplyr::any_of("shes_adint_wt_sc"),
    !!paste0("intsc", config$short_year, "wt") :=
      dplyr::any_of("shes_adintsc_wt_sc"),
    !!paste0("cint", config$short_year, "wt") :=
      dplyr::any_of("shes_child_wt_sc"),
    !!paste0("cmint", config$short_year, "wt") :=
      dplyr::any_of("shes_cmain_wt_sc"),
    !!paste0("cva", config$short_year, "wt") :=
      dplyr::any_of("shes_cva_wt_sc"),
    !!paste0("bio", config$short_year, "wt") :=
      dplyr::any_of("shes_bio_wt_sc"),
    !!paste0("biophy", config$short_year, "wt") :=
      dplyr::any_of("shes_biophy_wt_sc"),
    !!paste0("vera", config$short_year, "wt") :=
      dplyr::any_of("shes_vera_wt_sc")
  ) %>%
  dplyr::arrange(pserial)


### 4 - Export final weights ----

message("Export final SHeS weights")

# Export final household and individual weight datasets
readr::write_csv(
  hh_wts,
  file.path(
    config$output_folder,
    config$output_name_hh
  )
)

readr::write_csv(
  ind_wts,
  file.path(
    config$output_folder,
    config$output_name_ind
  )
)

message("11_collate_weights.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())