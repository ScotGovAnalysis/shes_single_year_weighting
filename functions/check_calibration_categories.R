#' Check calibration categories
#'
#' Checks that categorical variables included in the calibration model have
#' matching categories in the survey data and population totals. The weighting
#' process is stopped if categories are missing from either source.
#'
#' A warning is produced where any calibration category contains fewer than
#' 20 observations.
#'
#' @param data A data frame containing the calibration variables.
#' @param totals A data frame containing population totals with calibration
#' category names stored in `name`.
#' @param model Formula specifying the calibration model.
#' @param min_count Minimum number of observations required in each category
#' before a warning is produced. Defaults to `20`.
#'
#' @returns The input data frame invisibly if all calibration category checks
#' pass. An error is thrown where categories do not match.
#'
shes_check_calibration_categories <- function(
    data,
    totals,
    model,
    min_count = 20
) {
  
  # Extract variables used in the calibration model
  calibration_vars <- all.vars(model)
  
  # Check all calibration variables are present in the data
  missing_vars <- setdiff(
    calibration_vars,
    names(data)
  )
  
  if (length(missing_vars) > 0) {
    stop(
      "Calibration category check failed. Variables missing from data: ",
      paste(missing_vars, collapse = ", "),
      ". Halting execution."
    )
  }
  
  # Check each categorical calibration variable
  for (var in calibration_vars) {
    
    # Skip non categorical calibration variables
    if (!is.character(data[[var]]) && !is.factor(data[[var]])) {
      next
    }
    
    # Extract categories present in the survey data
    data_categories <- data[[var]] %>%
      unique() %>%
      stats::na.omit() %>%
      as.character()
    
    # Extract corresponding categories from the population totals
    total_categories <- totals$name[
      startsWith(
        tolower(totals$name),
        tolower(var)
      )
    ]
    
    # Remove the variable name to leave the category
    total_categories <- substring(
      total_categories,
      nchar(var) + 1
    )
    
    # Identify categories missing from the population totals
    missing_from_totals <- setdiff(
      data_categories,
      total_categories
    )
    
    if (length(missing_from_totals) > 0) {
      stop(
        "Calibration category check failed for ",
        var,
        ". Categories present in data but missing from totals: ",
        paste(missing_from_totals, collapse = ", "),
        ". Halting execution."
      )
    }
    
    # Identify categories in the totals that are absent from the data
    missing_from_data <- setdiff(
      total_categories,
      data_categories
    )
    
    if (length(missing_from_data) > 0) {
      stop(
        "Calibration category check failed for ",
        var,
        ". Categories present in totals but missing from data: ",
        paste(missing_from_data, collapse = ", "),
        ". Halting execution."
      )
    }
    
    
    # Check category sample sizes
    category_counts <- table(
      data[[var]],
      useNA = "no"
    )
    
    small_categories <- category_counts[
      category_counts < min_count
    ]
    
    if (length(small_categories) > 0) {
      warning(
        "Small calibration categories detected for ",
        var,
        ": ",
        paste(
          paste0(
            names(small_categories),
            " (n = ",
            small_categories,
            ")"
          ),
          collapse = ", "
        ),
        ". Calbration may fail. Consider combining categories."
      )
    }
  }
  
  # Confirm categories match
  print(paste0(
    "Calibration category check passed: ",
    "data categories matches calibration totals, continuing...")
  )
  
  invisible(data)
}
