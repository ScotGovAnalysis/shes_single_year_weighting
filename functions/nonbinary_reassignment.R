#' Reassign non-binary sex for calibration
#'
#' Applies any survey-year-specific sex recodes defined in the configuration
#' before randomly assigning remaining records that are not coded as male or
#' female. This produces a binary sex variable compatible with the NRS
#' population estimates used for calibration.
#'
#' Survey-year-specific recodes take priority over random assignment. For
#' example, where `survey_year = 2025`, recodes are taken from
#' `config$nonbinary$y2025`.
#'
#' Any records remaining outside codes 1 and 2 are then randomly divided
#' between the two categories. A fixed seed makes the assignment reproducible.
#'
#' @param data Data frame containing the sex variable and `pserial`.
#' @param sex_column Character string giving the name of the sex variable.
#' Defaults to `"sex"`.
#' @param recodes Named list containing survey-year-specific recodes.
#' Defaults to `config$nonbinary`.
#' @param survey_year Survey year used to select the relevant recode table.
#' Defaults to `config$survey_year`.
#' @param seed Seed used for random assignment. Defaults to `123`.
#'
#' @return Data frame with survey-year-specific recodes applied and any
#' remaining non-binary values randomly reassigned to 1 or 2.
#'
shes_nonbinary_reassignment <- function(
    data,
    sex_column = "sex",
    recodes = config$nonbinary,
    survey_year = config$survey_year,
    seed = 123
) {
  
  ### 1 - Prepare sex variable ----
  
  # Convert sex to character so configured and randomly assigned values use a
  # consistent type
  data <- data %>%
    dplyr::mutate(
      "{sex_column}" := as.character(.data[[sex_column]])
    )
  
  
  ### 2 - Apply survey-year-specific recodes ----
  
  # Construct the list name corresponding to the survey year. For example,
  # survey year 2025 uses config$nonbinary$y2025.
  recode_year <- paste0("y", survey_year)
  
  if (recode_year %in% names(recodes)) {
    
    nonbinary_recodes <- recodes[[recode_year]] %>%
      dplyr::mutate(
        sex_recode = as.character(sex)
      ) %>%
      dplyr::select(
        pserial,
        sex_recode
      )
    
    # Apply configured values first. Where no configured value is supplied,
    # retain the existing sex value.
    data <- data %>%
      dplyr::left_join(
        nonbinary_recodes,
        by = "pserial"
      ) %>%
      dplyr::mutate(
        "{sex_column}" := dplyr::coalesce(
          sex_recode,
          .data[[sex_column]]
        )
      ) %>%
      dplyr::select(
        -sex_recode
      )
  }
  
  
  ### 3 - Randomly assign remaining non-binary records ----
  
  # Identify records that remain outside the male and female categories after
  # the configured recodes have been applied.
  reassignment_index <- which(
    !data[[sex_column]] %in% c("1", "2")
  )
  
  n_reassign <- length(reassignment_index)
  
  if (n_reassign > 0) {
    
    # Set the seed immediately before sampling so assignments are reproducible
    set.seed(seed)
    
    # Randomise the order of the outstanding records
    shuffled <- sample(
      reassignment_index
    )
    
    # Assign approximately half to category 1 and the remainder to category 2
    half <- floor(n_reassign / 2)
    
    if (half > 0) {
      data[[sex_column]][shuffled[seq_len(half)]] <- "1"
    }
    
    if (half < n_reassign) {
      data[[sex_column]][
        shuffled[seq.int(half + 1, n_reassign)]
      ] <- "2"
    }
    
    message(
      n_reassign,
      " record",
      ifelse(n_reassign == 1, " was", "s were"),
      " randomly reassigned to sex categories 1 and 2."
    )
  }
  
  
  ### 4 - Convert sex to factor ----
  
  data[[sex_column]] <- factor(
    data[[sex_column]],
    levels = c("1", "2")
  )
  
  return(data)
}