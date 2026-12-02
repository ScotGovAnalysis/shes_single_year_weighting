#' Run forward and backward logistic regression selection
#'
#' Replicates the logistic regression model selection used in the SAS
#' weighting programs as closely as possible in R.
#'
#' The function:
#'
#'  - Treats all regressors as categorical variables, matching CLASS
#'  - Uses effect coding to replicate the SAS parameterisation
#'  - Runs forward selection using Rao score tests and SLENTRY = 0.05
#'  - Runs backward elimination using Type III Wald tests and SLSTAY = 0.10
#'  - Forces variables in keep_vars to remain in both selection methods
#'  - Selects the forward or backward model with the lowest AIC
#'  - Recreates the modelling dataset using only the selected variables
#'  - Refits the final model after removing relevant missing values
#'  - Exports the final model formula and model summary
#'
#' @param df Source dataset used to create the modelling datasets.
#' @param outcome Binary outcome variable coded 0 and 1.
#' @param keep_vars Regressors that must remain in the model.
#' @param candidate_vars Regressors considered during model selection.
#' @param add_var Additional variables retained in the final dataset.
#' @param weight_var Logistic regression weight variable.
#' @param slentry Significance level required for forward entry.
#' @param slstay Significance level required to remain during backward
#'   elimination.
#' @param maxiter Maximum number of logistic regression iterations.
#' @param script_name Name used when exporting the final model outputs.
#'
#' @return A list containing the variables and models produced by forward and
#'   backward selection, the selected model, and the refitted final model.
#'
shes_logistic_regression <- function(
    df,
    outcome = config$outcome,
    keep_vars = config$keep_vars,
    candidate_vars = config$candidate_vars,
    add_var = c(
      "tempwt", "shes_adint_wt", "agesex", "pserial", "chhseriala"
    ),
    weight_var = "tempwt",
    slentry = 0.05,
    slstay = 0.10,
    maxiter = 20,
    script_name = NULL) {
  
  # SET UP MODEL PARAMETERS ----
  
  # Save the existing R contrast settings and restore them when the function
  # finishes, so this function does not change contrast settings globally.
  old_contrasts <- getOption("contrasts")
  on.exit(options(contrasts = old_contrasts), add = TRUE)
  
  # Use sum contrasts to replicate SAS effect coding for CLASS variables.
  options(contrasts = c("contr.sum", "contr.poly"))
  
  # Remove duplicated variables. Variables specified in keep_vars take
  # precedence and are therefore removed from the candidate list.
  keep_vars <- unique(keep_vars)
  candidate_vars <- setdiff(unique(candidate_vars), keep_vars)
  all_vars <- unique(c(keep_vars, candidate_vars))
  
  # Variables required for model selection. Additional variables in add_var
  # are retained for later processing but do not determine the analysis sample.
  required_vars <- unique(c(outcome, weight_var, all_vars))
  
  # Stop immediately if a variable required for modelling is not available.
  missing_vars <- setdiff(required_vars, names(df))
  
  if (length(missing_vars) > 0) {
    stop(
      "The following required variables are missing from df: ",
      paste(missing_vars, collapse = ", "),
      call. = FALSE
    )
  }
  
  ### 1 - Check model variables ----
  
  all_vars <- unique(c(keep_vars, candidate_vars))
  model_vars <- unique(c(outcome, all_vars))
  
  # Check for missing values
  na_vars <- model_vars[
    vapply(
      df[model_vars],
      anyNA,
      logical(1)
    )
  ]
  
  if (length(na_vars) > 0) {
    stop(
      "Missing values detected in model variables: ",
      paste(na_vars, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  
  # Check for negative values
  negative_vars <- model_vars[
    vapply(
      df[model_vars],
      function(x) {
        is.numeric(x) && any(x < 0, na.rm = TRUE)
      },
      logical(1)
    )
  ]
  
  if (length(negative_vars) > 0) {
    stop(
      "Negative values detected in model variables: ",
      paste(negative_vars, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  
  # CREATE SELECTION DATASET ----
  
  # Create one complete-case dataset containing all potential regressors.
  #
  # The same observations must be used for every forward and backward
  # comparison. Otherwise, differences between candidate models could be
  # caused by changes in the analysis sample rather than the added or removed
  # variable.
  #
  # Negative numeric values are treated as missing because negative survey
  # codes represent responses such as not applicable, refused or don't know.
  logit <- df |>
    dplyr::select(
      dplyr::all_of(required_vars),
      dplyr::any_of(add_var)
    ) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::where(is.numeric),
        ~ replace(.x, .x < 0, NA)
      )
    ) |>
    tidyr::drop_na(dplyr::all_of(required_vars))
  
  # Selection cannot proceed if complete-case filtering removes every record.
  if (nrow(logit) == 0) {
    stop(
      "No complete observations remain for model selection.",
      call. = FALSE
    )
  }
  
  # PREPARE OUTCOME AND REGRESSORS ----
  
  # SAS uses EVENT='1', so explicitly ensure R models outcome = 1 rather than
  # relying on the ordering of factor levels.
  outcome_values <- as.character(logit[[outcome]])
  
  if (!all(outcome_values %in% c("0", "1"))) {
    stop(
      outcome,
      " must contain only 0 and 1 after missing values are removed.",
      call. = FALSE
    )
  }
  
  logit[[outcome]] <- as.integer(outcome_values)
  
  # All variables in the SAS CLASS statement are categorical, regardless of
  # the number of distinct values. Convert every regressor to a factor and
  # remove levels which are not represented in the selection dataset.
  logit <- logit |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(all_vars),
        ~ droplevels(factor(.x))
      )
    )
  
  # A categorical regressor requires at least two observed levels to estimate
  # an effect. Stop and identify any variables which cannot be estimated.
  level_counts <- vapply(logit[all_vars], nlevels, integer(1))
  one_level_vars <- names(level_counts[level_counts < 2])
  
  if (length(one_level_vars) > 0) {
    stop(
      paste0(
        "The following regressors have fewer than two observed levels ",
        "in the selection dataset: ",
        paste(one_level_vars, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }
  
  # CHECK MODEL WEIGHTS ----
  
  # Logistic regression weights must be finite and non-negative, with at least
  # one positive value.
  if (any(!is.finite(logit[[weight_var]]))) {
    stop(weight_var, " contains non-finite values.", call. = FALSE)
  }
  
  if (any(logit[[weight_var]] < 0)) {
    stop(weight_var, " contains negative values.", call. = FALSE)
  }
  
  if (all(logit[[weight_var]] == 0)) {
    stop(
      weight_var,
      " does not contain any positive weights.",
      call. = FALSE
    )
  }
  
  # HELPER FUNCTIONS ----
  
  # Construct a model formula from a vector of regressor names. Using
  # reformulate() avoids constructing and parsing formulas manually.
  make_formula <- function(variables) {
    stats::reformulate(termlabels = variables, response = outcome)
  }
  
  # Fit a logistic regression to the fixed selection dataset. All selection
  # models use identical observations, weights and fitting controls.
  fit_selection_model <- function(variables) {
    suppressWarnings(
      stats::glm(
        formula = make_formula(variables),
        data = logit,
        family = stats::binomial(),
        weights = logit[[weight_var]],
        control = stats::glm.control(maxit = maxiter),
        na.action = stats::na.fail,
        model = TRUE,
        x = TRUE,
        y = TRUE
      )
    )
  }
  
  # Identify whether the design matrix has more columns than estimable
  # parameters. This can occur when categories are sparse or collinear.
  model_is_rank_deficient <- function(model) {
    model$rank < ncol(stats::model.matrix(model))
  }
  
  # Return the names of coefficients which R could not estimate because they
  # are aliased with other coefficients in the model.
  model_aliases <- function(model) {
    coefficients <- stats::coef(model)
    names(coefficients)[is.na(coefficients)]
  }
  
  # FORWARD SCORE TEST HELPER ----
  
  # Test every remaining candidate against the current forward model.
  #
  # SAS PROC LOGISTIC forward selection assesses effects which are not yet in
  # the model using score chi-squared tests. stats::anova(test = "Rao") gives
  # the corresponding Rao score test in R.
  get_forward_score_tests <- function(current_vars, remaining_vars) {
    
    if (length(remaining_vars) == 0) {
      return(
        tibble::tibble(
          variable = character(),
          score_chisq = numeric(),
          df = numeric(),
          pvalue = numeric(),
          rank_deficient = logical(),
          aliases = character()
        )
      )
    }
    
    # Fit the model containing variables which have already entered.
    current_fit <- fit_selection_model(current_vars)
    
    # Add each remaining candidate separately and compare the expanded model
    # with the current model using a Rao score test.
    results <- lapply(
      remaining_vars,
      function(candidate) {
        
        expanded_vars <- c(current_vars, candidate)
        expanded_fit <- fit_selection_model(expanded_vars)
        
        # Return NULL for this candidate if the score test cannot be produced.
        # The other candidate variables can still be assessed.
        score_table <- tryCatch(
          stats::anova(current_fit, expanded_fit, test = "Rao"),
          error = function(e) NULL
        )
        
        if (is.null(score_table)) {
          message(
            "Forward score test could not be calculated for ",
            candidate,
            "."
          )
          return(NULL)
        }
        
        # Locate the p-value and Rao statistic columns rather than relying on
        # one specific column name across versions of R.
        p_column <- grep("^Pr\\(", names(score_table), value = TRUE)
        score_column <- intersect(
          c("Rao", "Rao score"),
          names(score_table)
        )
        
        if (
          length(p_column) != 1 ||
          length(score_column) != 1 ||
          !"Df" %in% names(score_table)
        ) {
          message(
            "Forward score test output could not be interpreted for ",
            candidate,
            ". Columns returned: ",
            paste(names(score_table), collapse = ", ")
          )
          return(NULL)
        }
        
        # Row 2 contains the comparison of the expanded model with the current
        # model, and therefore gives the score test for the candidate effect.
        score_chisq <- score_table[[score_column]][2]
        test_df <- score_table[["Df"]][2]
        pvalue <- score_table[[p_column]][2]
        
        if (
          length(pvalue) != 1 ||
          is.na(pvalue) ||
          !is.finite(pvalue)
        ) {
          message(
            "Forward score test returned no valid p-value for ",
            candidate,
            "."
          )
          return(NULL)
        }
        
        # Store the test results and information about any rank deficiency.
        tibble::tibble(
          variable = candidate,
          score_chisq = as.numeric(score_chisq),
          df = as.numeric(test_df),
          pvalue = as.numeric(pvalue),
          rank_deficient = model_is_rank_deficient(expanded_fit),
          aliases = paste(model_aliases(expanded_fit), collapse = ", ")
        )
      }
    )
    
    # Candidates which could not produce a valid score test returned NULL.
    # Remove these before combining the results.
    results <- Filter(Negate(is.null), results)
    
    if (length(results) == 0) {
      return(
        tibble::tibble(
          variable = character(),
          score_chisq = numeric(),
          df = numeric(),
          pvalue = numeric(),
          rank_deficient = logical(),
          aliases = character()
        )
      )
    }
    
    dplyr::bind_rows(results)
  }
  
  # BACKWARD WALD TEST HELPER ----
  
  # Obtain Type III Wald p-values for all effects currently in the backward
  # model. These are used to identify the least significant removable effect.
  get_backward_wald_tests <- function(model) {
    
    # singular.ok = TRUE allows testing to continue when sparse categories
    # produce aliased coefficients.
    wald <- tryCatch(
      car::Anova(
        model,
        type = "III",
        test.statistic = "Wald",
        singular.ok = TRUE
      ),
      error = function(e) {
        message(
          "The backward Wald tests could not be calculated: ",
          conditionMessage(e)
        )
        return(NULL)
      }
    )
    
    if (is.null(wald)) {
      return(
        tibble::tibble(
          variable = character(),
          df = numeric(),
          pvalue = numeric()
        )
      )
    }
    
    # Convert the car::Anova output to a data frame and retain the row names,
    # which contain the names of the regression effects.
    wald <- as.data.frame(wald)
    wald$variable <- rownames(wald)
    
    # Identify the p-value column without assuming its exact name.
    p_column <- grep("^Pr", names(wald), value = TRUE)
    
    if (length(p_column) != 1) {
      stop(
        paste0(
          "Could not identify the p-value column in the backward ",
          "Type III Wald table. Columns returned were: ",
          paste(names(wald), collapse = ", ")
        ),
        call. = FALSE
      )
    }
    
    # Retain the degrees of freedom where these are available. They are useful
    # diagnostically but are not required by the elimination decision.
    df_column <- grep("^Df$|^df$", names(wald), value = TRUE)
    
    if (length(df_column) == 1) {
      df_value <- as.numeric(wald[[df_column]])
    } else {
      df_value <- rep(NA_real_, nrow(wald))
    }
    
    tibble::tibble(
      variable = wald$variable,
      df = df_value,
      pvalue = as.numeric(wald[[p_column]])
    )
  }
  
  # FORWARD SELECTION ----
  
  # SAS equivalents:
  #
  # selection=forward
  # include=Nkeep
  # slentry=0.05
  #
  # Start with the mandatory variables. At each step, test every remaining
  # candidate and enter the variable with the smallest score-test p-value,
  # provided its p-value is below slentry.
  message("Run forward selection")
  
  forward_vars <- keep_vars
  remaining_vars <- candidate_vars
  forward_history <- list()
  forward_step <- 0L
  
  repeat {
    
    # Stop if every candidate variable has already entered the model.
    if (length(remaining_vars) == 0) {
      message(
        "Forward selection stopped because all candidate variables ",
        "have entered the model."
      )
      break
    }
    
    # Calculate score tests for all candidates not currently in the model.
    score_results <- get_forward_score_tests(
      current_vars = forward_vars,
      remaining_vars = remaining_vars
    )
    
    # Stop if no remaining candidate can produce a valid score test.
    if (nrow(score_results) == 0) {
      message(
        "Forward selection stopped because no remaining candidate ",
        "produced a valid score test."
      )
      break
    }
    
    # Rank candidates by p-value. The original candidate order is used to
    # break exact p-value ties consistently.
    score_results <- score_results |>
      dplyr::mutate(
        variable_order = match(variable, candidate_vars)
      ) |>
      dplyr::arrange(pvalue, variable_order)
    
    forward_step <- forward_step + 1L
    
    # Store all candidate tests from this step for later inspection.
    forward_history[[forward_step]] <- score_results |>
      dplyr::mutate(
        step = forward_step,
        variables_before_step = paste(forward_vars, collapse = ", ")
      )
    
    # The first row is the candidate with the smallest p-value.
    best_result <- score_results[1, , drop = FALSE]
    best_var <- best_result$variable[[1]]
    best_p <- best_result$pvalue[[1]]
    
    # SAS SLENTRY logic: stop when the best remaining candidate does not meet
    # the required entry significance level.
    if (best_p >= slentry) {
      message(
        "Forward selection stopped. Lowest score-test p-value = ",
        format.pval(best_p, digits = 5, eps = 1e-10),
        " (",
        best_var,
        ")"
      )
      break
    }
    
    message(
      "Forward add: ",
      best_var,
      " (p = ",
      format.pval(best_p, digits = 5, eps = 1e-10),
      ")"
    )
    
    # Report rank deficiency without stopping selection. This is particularly
    # useful for identifying problems caused by very sparse factor levels.
    if (isTRUE(best_result$rank_deficient[[1]])) {
      message(
        "The model containing ",
        best_var,
        " is rank deficient",
        if (nzchar(best_result$aliases[[1]])) {
          paste0(
            ". Aliased coefficients: ",
            best_result$aliases[[1]]
          )
        } else {
          ""
        },
        "."
      )
    }
    
    # Add the selected candidate and remove it from the remaining candidates.
    forward_vars <- c(forward_vars, best_var)
    remaining_vars <- setdiff(remaining_vars, best_var)
  }
  
  # Combine the results from each forward-selection step into one table.
  if (length(forward_history) > 0) {
    forward_history <- dplyr::bind_rows(forward_history)
  } else {
    forward_history <- tibble::tibble()
  }
  
  # BACKWARD ELIMINATION ----
  
  # SAS equivalents:
  #
  # selection=backward
  # include=Nkeep
  # slstay=0.10
  #
  # Start with all regressors. At each step, remove the candidate variable
  # with the largest Type III Wald p-value, provided it is at least slstay.
  # Variables listed in keep_vars are never eligible for removal.
  message("Run backward elimination")
  
  backward_vars <- c(keep_vars, candidate_vars)
  backward_history <- list()
  backward_step <- 0L
  
  repeat {
    
    # Fit the current backward model and obtain Type III Wald tests.
    backward_fit_step <- fit_selection_model(backward_vars)
    
    # Remove the intercept, mandatory variables and effects without valid
    # p-values from consideration for elimination.
    wald_results <- get_backward_wald_tests(backward_fit_step) |>
      dplyr::filter(
        variable != "(Intercept)",
        !variable %in% keep_vars,
        !is.na(pvalue),
        is.finite(pvalue)
      )
    
    # Stop if none of the remaining candidate effects can be assessed.
    if (nrow(wald_results) == 0) {
      message(
        "Backward elimination stopped because no removable variable ",
        "produced a valid Wald test."
      )
      break
    }
    
    # Rank candidates from largest to smallest p-value. Original candidate
    # order is used to break exact ties.
    wald_results <- wald_results |>
      dplyr::mutate(
        variable_order = match(variable, candidate_vars)
      ) |>
      dplyr::arrange(dplyr::desc(pvalue), variable_order)
    
    backward_step <- backward_step + 1L
    
    # Store the Wald tests from this step for later inspection.
    backward_history[[backward_step]] <- wald_results |>
      dplyr::mutate(
        step = backward_step,
        variables_before_step = paste(backward_vars, collapse = ", ")
      )
    
    # The first row is the removable candidate with the largest p-value.
    worst_result <- wald_results[1, , drop = FALSE]
    worst_var <- worst_result$variable[[1]]
    worst_p <- worst_result$pvalue[[1]]
    
    # SAS SLSTAY logic: stop once every removable variable has p < slstay.
    if (worst_p < slstay) {
      message(
        "Backward elimination stopped. Highest Wald-test p-value = ",
        format.pval(worst_p, digits = 5, eps = 1e-10),
        " (",
        worst_var,
        ")"
      )
      break
    }
    
    message(
      "Backward remove: ",
      worst_var,
      " (p = ",
      format.pval(worst_p, digits = 5, eps = 1e-10),
      ")"
    )
    
    # Remove the least significant candidate and repeat the process.
    backward_vars <- setdiff(backward_vars, worst_var)
  }
  
  # Combine the results from each backward-elimination step into one table.
  if (length(backward_history) > 0) {
    backward_history <- dplyr::bind_rows(backward_history)
  } else {
    backward_history <- tibble::tibble()
  }
  
  # SELECT FINAL SET OF VARIABLES ----
  
  # Refit the models selected by the forward and backward procedures on the
  # same selection dataset so their AIC values are directly comparable.
  message("Selecting best model")
  
  forward_fit <- fit_selection_model(forward_vars)
  backward_fit <- fit_selection_model(backward_vars)
  
  # Select whichever procedure produced the model with the lower AIC.
  if (backward_fit$aic < forward_fit$aic) {
    selected_method <- "backward"
    selected_vars <- backward_vars
    selected_model <- backward_fit
  } else {
    selected_method <- "forward"
    selected_vars <- forward_vars
    selected_model <- forward_fit
  }
  
  # In 2022, the AIC values were almost identical.
  # It twas decided at the time to use the variables from the forward
  # selection
  if(config$survey_year == 2022){
    selected_method <- "backward"
    selected_vars <- backward_vars
    selected_model <- backward_fit
  }
  
  message(
    "Selected the ",
    selected_method,
    " model with AIC = ",
    round(selected_model$aic, 5)
  )
  
  # CREATE FINAL MODEL DATASET ----
  
  # The selection dataset removed records missing any potential regressor.
  # Once the final variables are known, return to the original dataset and
  # remove records only when the outcome, weight or a selected regressor is
  # missing. This allows records missing an unselected variable back into the
  # final model.
  message("Create final model dataset")
  
  final_required_vars <- unique(c(outcome, weight_var, selected_vars))
  
  logit_final <- df |>
    dplyr::select(
      dplyr::all_of(final_required_vars),
      dplyr::any_of(add_var)
    ) |>
    dplyr::mutate(
      dplyr::across(
        dplyr::where(is.numeric),
        ~ replace(.x, .x < 0, NA)
      )
    ) |>
    tidyr::drop_na(dplyr::all_of(final_required_vars))
  
  if (nrow(logit_final) == 0) {
    stop(
      "No complete observations remain for the final model.",
      call. = FALSE
    )
  }
  
  # Again explicitly code the outcome as integer 0/1 so the final model
  # estimates the probability of outcome = 1.
  final_outcome_values <- as.character(logit_final[[outcome]])
  
  if (!all(final_outcome_values %in% c("0", "1"))) {
    stop(
      outcome,
      " must contain only 0 and 1 in the final model dataset.",
      call. = FALSE
    )
  }
  
  logit_final[[outcome]] <- as.integer(final_outcome_values)
  
  # Apply the same factor and effect-coding structure used during selection.
  # droplevels() removes categories no longer represented in the larger final
  # complete-case dataset.
  logit_final <- logit_final |>
    dplyr::mutate(
      dplyr::across(
        dplyr::all_of(selected_vars),
        ~ droplevels(factor(.x))
      )
    )
  
  # Check again for regressors with fewer than two observed levels because
  # the final model is being fitted to a newly constructed dataset.
  final_level_counts <- vapply(
    logit_final[selected_vars],
    nlevels,
    integer(1)
  )
  
  final_one_level_vars <- names(
    final_level_counts[final_level_counts < 2]
  )
  
  if (length(final_one_level_vars) > 0) {
    stop(
      paste0(
        "The following selected variables have fewer than two levels ",
        "in the final model dataset: ",
        paste(final_one_level_vars, collapse = ", "),
        "."
      ),
      call. = FALSE
    )
  }
  
  # FIT FINAL MODEL ----
  
  message("Run final model")
  
  # Reconstruct the formula from the variables selected above.
  final_formula <- make_formula(selected_vars)
  
  # Fit the final logistic regression using the less restrictive final
  # complete-case dataset rather than the dataset used during selection.
  final_model <- suppressWarnings(
    stats::glm(
      formula = final_formula,
      data = logit_final,
      family = stats::binomial(),
      weights = logit_final[[weight_var]],
      control = stats::glm.control(maxit = maxiter),
      na.action = stats::na.fail,
      model = TRUE,
      x = TRUE,
      y = TRUE
    )
  )
  
  # Warn rather than stop if the model reaches the maximum number of
  # iterations without converging, so the fitted object remains available.
  if (!isTRUE(final_model$converged)) {
    warning(
      "The final model did not converge within ",
      maxiter,
      " iterations.",
      call. = FALSE
    )
  }
  
  # Check whether any coefficients in the final model are non-estimable.
  final_aliases <- model_aliases(final_model)
  final_rank_deficient <- model_is_rank_deficient(final_model)
  
  if (final_rank_deficient) {
    warning(
      paste0(
        "The final model is rank deficient.",
        if (length(final_aliases) > 0) {
          paste0(
            " Aliased coefficients: ",
            paste(final_aliases, collapse = ", "),
            "."
          )
        } else {
          ""
        }
      ),
      call. = FALSE
    )
  }
  
  # Show how many observations were available for selection and how many are
  # available after rebuilding the dataset for the selected model.
  message("Selection dataset observations: ", nrow(logit))
  message("Final model observations: ", nrow(logit_final))
  
  # EXPORT FINAL MODEL OUTPUTS ----
  
  # Save the final formula separately so the variables used in the final
  # weighting model can be checked without opening the full model output.
  writeLines(
    deparse(final_model$formula),
    paste0(config$output_folder, '/',
           script_name, "_final_logistic_regression_formula", ".txt")
    )
  
  
  # Save the complete R model summary, including coefficients, standard
  # errors, tests, deviance and AIC.
  capture.output(
    summary(final_model),
    file = paste0(config$output_folder, '/',
                  script_name, "_final_logistic_regression_model", ".txt")
    )
  
  
  # RETURN RESULTS ----
  
  # Return both selection procedures as well as the final refitted model so
  # that model selection can be reviewed or diagnosed if required.
  return(
    list(
      forward_vars = forward_vars,
      backward_vars = backward_vars,
      forward_history = forward_history,
      backward_history = backward_history,
      forward_model = forward_fit,
      backward_model = backward_fit,
      selected_method = selected_method,
      selected_vars = selected_vars,
      selected_model = selected_model,
      final_model_data = logit_final,
      final_model = final_model,
      final_model_converged = final_model$converged,
      final_model_rank_deficient = final_rank_deficient,
      final_model_aliases = final_aliases
    )
  )
}