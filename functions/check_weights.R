#' Validate calibrated weights
#'
#' Checks the calibrated and scaled weights produced by calibration. Validation
#' stops the weighting process if the number of records is incorrect, weights
#' contain invalid values, or weight totals do not match their expected totals.
#'
#' The unscaled calibrated weight is expected to sum to the target population
#' total. The corresponding scaled weight, identified by the `_sc` suffix, is
#' expected to sum to the number of observations and have a mean of one.
#'
#' @param data A data frame containing the calibrated and scaled weights.
#' @param expected_n Expected number of observations in the calibrated dataset.
#' @param population_total Population total used in calibration.
#' @param weight Character string giving the name of the calibrated weight.
#' @param tolerance Numeric tolerance used when comparing weight totals.
#' Defaults to `1e-6`.
#'
#' @returns The input data frame invisibly if all validation checks pass.
#' An error is thrown if any check fails.
#'
shes_check_weights <- function(
    data,
    expected_n,
    population_total,
    weight,
    tolerance = 1e-6
) {
  
  # Define calibrated and scaled weight names
  weights <- c(
    weight,
    paste0(weight, "_sc")
  )
  
  # Check number of records
  if (nrow(data) != expected_n) {
    stop(paste0(
      "Calibration check failed: expected ",
      expected_n,
      " records but found ",
      nrow(data),
      ". Halting execution."
    ))
  }
  
  print(paste0(
    "Record count check passed: ",
    nrow(data),
    " records, continuing..."
  ))
  
  # Check each weight
  for (wt in weights) {
    
    values <- data[[wt]]
    
    # Check for missing weights
    if (anyNA(values)) {
      stop(paste0(
        "Calibration check failed: ",
        wt,
        " contains ",
        sum(is.na(values)),
        " missing values. Halting execution."
      ))
    }
    
    # Check for non finite weights
    if (any(!is.finite(values))) {
      stop(paste0(
        "Calibration check failed: ",
        wt,
        " contains non finite values. Halting execution."
      ))
    }
    
    # Check for non positive weights
    if (any(values <= 0)) {
      stop(paste0(
        "Calibration check failed: ",
        wt,
        " contains ",
        sum(values <= 0),
        " non positive values. Halting execution."
      ))
    }
    
    # Set expected weight total
    expected_sum <- if (grepl("_sc$", wt)) {
      expected_n
    } else {
      population_total
    }
    
    actual_sum <- sum(values)
    
    # Check weight total
    if (!isTRUE(all.equal(
      actual_sum,
      expected_sum,
      tolerance = tolerance
    ))) {
      stop(paste0(
        "Calibration check failed: ",
        wt,
        " sums to ",
        round(actual_sum, 4),
        " but expected ",
        round(expected_sum, 4),
        ". Halting execution."
      ))
    }
    
    print(paste0(
      "Weight sum check passed: ",
      wt,
      " sums to ",
      round(actual_sum, 4),
      ", continuing..."
    ))
    
    # Check mean of scaled weight
    if (grepl("_sc$", wt)) {
      
      actual_mean <- mean(values, na.rm = TRUE)
      
      if (!isTRUE(all.equal(
        actual_mean,
        1,
        tolerance = tolerance
      ))) {
        stop(
          "Calibration check failed: ",
          wt,
          " has a mean of ",
          round(actual_mean, 4),
          " but expected 1. Halting execution."
        )
      }
      
      print(paste0(
        "Mean check passed: ",
        wt,
        " has a mean of ",
        round(actual_mean, 4),
        ", continuing..."
      ))
    }
  }
  
  invisible(data)
}
