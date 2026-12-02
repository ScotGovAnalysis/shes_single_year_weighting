#' Calibrate survey weights to population totals
#'
#' Calibrates survey weights to specified population totals using the supplied
#' calibration model and preweight. Character variables included in the model
#' are converted to factors before calibration.
#'
#' @param rf.data Data frame containing the survey records, calibration
#' variables and preweight.
#' 
#' @param df.population Data frame containing the population totals used for
#' calibration.
#' 
#' @param ids Formula identifying the survey record identifier. Defaults to
#' `~pserial`.
#' 
#' @param strata Optional formula identifying the sampling strata. Defaults to
#' `NULL`.
#' 
#' @param model Formula specifying the calibration model. Defaults to
#' `~hh2 + agesex - 1`.
#' 
#' @param preweight Formula identifying the weight entering calibration.
#' Defaults to `~preweight`.
#' 
#' @param calfun Calibration function to use. Defaults to `"linear"`.
#' @param bounds Numeric vector giving the lower and upper bounds for
#' calibration. Defaults to `c(-Inf, Inf)`.
#' 
#' @param aggregate.stage Optional sampling stage at which calibration weights
#' should be constant. Defaults to `NULL`.
#' 
#' @param sigma2 Optional variance specification used during calibration.
#' Defaults to `NULL`.
#'
#' @returns A list containing the calibrated dataset (`data`), the population
#' template generated from the calibration model (`poptemp`), and the matched
#' population totals used in calibration (`poptot`).
#'
shes_calibrate_weights <- function(rf.data,
                                   df.population,
                                   ids = ~pserial,
                                   strata = NULL,
                                   model = ~hh2 + agesex - 1,
                                   preweight = ~preweight,
                                   calfun = "linear",
                                   bounds = c(-Inf, Inf),
                                   aggregate.stage = NULL,
                                   sigma2 = NULL) {
  
  options(contrasts = c("contr.treatment", "contr.poly"))
  
  message('Run calibration')
  
  # Extract the preweight variable name
  preweight_var <- all.vars(preweight)
  
  # Check that a single valid preweight variable has been supplied
  if (length(preweight_var) != 1) {
    stop("`preweight` must contain exactly one variable.")
  }
  
  if (!preweight_var %in% names(rf.data)) {
    stop(
      "Preweight variable '",
      preweight_var,
      "' is not present in the data."
    )
  }
  
  # Convert character calibration variables to factors
  rf.data <- rf.data %>%
    dplyr::mutate(
      dplyr::across(
        .cols = dplyr::all_of(
          all.vars(model)[
            sapply(rf.data[all.vars(model)], is.character)
          ]
        ),
        .fns = factor
      )
    )
  
  # Create population template from the calibration model
  pop <- pop.template(
    rf.data,
    calmodel = model
  )
  
  # Standardise SIMD population variable names
  df.population <- df.population %>%
    dplyr::mutate(
      name = dplyr::if_else(
        grepl("SIMD", name),
        tolower(name),
        name
      )
    )
  
  # Match supplied population totals to the population template
  pop2 <- t(pop)
  colnames(pop2) <- "NA"
  
  pop.names <- data.frame(
    name = rownames(pop2)
  )
  
  merge1 <- merge(
    pop.names,
    df.population,
    by = "name",
    all.x = TRUE,
    sort = FALSE
  )
  
  # Assign zero to population categories without a supplied total
  merge1[!complete.cases(merge1), "total"] <- 0
  
  # Reshape population totals for calibration
  merge2 <- data.frame(
    merge1[, "total"]
  )
  
  rownames(merge2) <- merge1[, "name"]
  
  merge3 <- t(merge2)
  
  final_pop <- data.frame(merge3)
  colnames(final_pop) <- colnames(merge3)
  
  # Ensure data and supplied preweight are in the required formats
  rf.data <- as.data.frame(rf.data)
  
  rf.data[[preweight_var]] <- as.numeric(
    as.character(rf.data[[preweight_var]])
  )
  
  # Create survey design using the supplied preweight
  des <- e.svydesign(
    data = rf.data,
    ids = ids,
    strata = strata,
    weights = preweight
  )
  
  # Calibrate survey weights to population totals
  calr <- e.calibrate(
    design = des,
    df.population = final_pop,
    calmodel = model,
    calfun = calfun,
    bounds = bounds,
    aggregate.stage = aggregate.stage,
    sigma2 = sigma2
  )
  
  # Return calibrated data and population totals used
  calrdata <- calr$variables
  
  list(
    data = calrdata,
    poptemp = pop,
    poptot = final_pop
  )
}
