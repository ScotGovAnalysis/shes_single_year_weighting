#' Run calibration and create scaled weights
#'
#' Performs calibration for a weighting dataset using the specified population
#' totals, calibration model and preweight. The calibrated weight is renamed
#' using `weight_name`, and a scaled version is created with a mean of
#' approximately one.
#'
#' The scaled weight is calculated as:
#'
#' \deqn{
#' \text{scaled weight} =
#' \text{calibrated weight}
#' \times
#' \frac{\text{number of observations}}
#' {\text{population total}}
#' }
#'
#' @param data A data frame containing the records and variables required for
#' calibration.
#' 
#' @param totals A data frame containing the population totals used for
#' calibration.
#' 
#' @param ids Formula identifying the survey record identifier, for example
#' `~serial_n` or `~pserial`.
#' 
#' @param model Formula specifying the calibration model.
#' 
#' @param bounds Numeric vector giving the lower and upper calibration bounds.
#' 
#' @param weight_name Character string giving the name of the final calibrated
#' weight.
#' 
#' @param population_total Numeric population total used to scale the calibrated
#' weight.
#' 
#' @param calfun Calibration function to use. Defaults to `"raking"`.
#'
#' @returns A list containing:
#' \itemize{
#'   \item `data`: calibrated data including the calibrated weight and its
#'   scaled version.
#'   \item `poptemp`: population template generated from the calibration model.
#'   \item `poptot`: population totals used in calibration.
#' }
#'
#' @examples
#' \dontrun{
#' result <- shes_run_calibration(
#'   data = household,
#'   totals = totals,
#'   ids = ~serial_n,
#'   model = ~hh2 + agesex - 1,
#'   bounds = c(-Inf, Inf),
#'   weight_name = "shes_hh_wt",
#'   population_total = 5385764,
#'   calfun = "raking"
#' )
#' }

shes_run_calibration <- function(
    data,
    totals,
    ids,
    model,
    bounds,
    weight_name,
    population_total,
    calfun = "raking"
) {
  
  # Store sample size for scaling the final calibrated weight
  n <- nrow(data)
  
  # Check calibration categories against population totals
  shes_check_calibration_categories(
    data = data,
    totals = totals,
    model = model
  )
  
  # check preweight matches pop totals
  if (!grepl("_hh", weight_name)) {
    if(all.equal(sum(data[['preweight']], na.rm = TRUE), population_total)){
      print('Sum of preweights matches population totals, continuing...')
    } else {
      stop(paste0('Sum of preweights (',  
                  sum(data[['preweight']], na.rm = TRUE),
                  ') matches population totals (',
                  population_total,
                  '). Halting execution.'))
    }
  }
  
  # Calibrate the preweight to population totals
  result <- shes_calibrate_weights(
    rf.data = data,
    df.population = totals,
    ids = ids,
    strata = NULL,
    model = model,
    preweight = ~preweight,
    calfun = calfun,
    bounds = bounds,
    sigma2 = NULL
  )
  
  # Rename the calibrated weight
  names(result$data)[
    names(result$data) == "preweight.cal"
  ] <- weight_name
  
  # Scale the calibrated weight to the sample size
  result$data[[paste0(weight_name, "_sc")]] <-
    result$data[[weight_name]] * (n / population_total)
  
  if (!grepl("_hh", weight_name)) {
  # Validate calibrated and scaled weights
  shes_check_weights(
    data = result$data,
    expected_n = n,
    population_total = population_total,
    weight = weight_name
  )
  }
  
  result
}
