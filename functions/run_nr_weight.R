#' Run non response model and create weight
#'
#' Runs the logistic regression model selection procedure and creates an
#' inverse probability non response weight from the predicted probability
#' of response.
#'
#' The final selected model is fitted using `shes_logistic_regression()`.
#' Predicted response probabilities are calculated for the complete case
#' modelling sample and converted to non response weights as `1 / probability`.
#'
#' @param data A data frame containing the outcome, model variables and
#' temporary model weight.
#' @param outcome Character string giving the name of the binary response
#' variable.
#' @param keep_vars Character vector containing variables that must remain in
#' the non response model.
#' @param candidate_vars Character vector containing variables to test during
#' model selection.
#' @param weight_name Character string giving the name of the non response
#' weight to create. Defaults to `"nr_weight"`.
#' @param add_var Character vector containing additional variables to retain
#' in the model output. Defaults to `tempwt`, `agesex` and `pserial`.
#'
#' @returns A list containing:
#' \itemize{
#'   \item `data`: complete case model data with `probability` and the inverse
#'   probability non response weight added.
#'   \item `model`: output from `shes_logistic_regression()`, including the
#'   forward, backward, selected and final models.
#' }

shes_run_nr_weight <- function(
    data,
    outcome,
    keep_vars,
    candidate_vars,
    weight_name = "nr_weight",
    add_var = c("tempwt", "agesex", "pserial"),
    script_name
) {
  
  # Select and fit the final non response model
  model <- shes_logistic_regression(
    df = data,
    outcome = outcome,
    keep_vars = keep_vars,
    candidate_vars = candidate_vars,
    add_var = add_var,
    script_name = script_name
  )
  
  # Calculate predicted response probability and inverse probability weight
  model$final_model_data <- model$final_model_data %>%
    dplyr::mutate(
      probability = stats::predict(
        model$final_model,
        type = "response"
      ),
      !!weight_name := 1 / probability
    )
  
  # Return model data and model selection outputs
  list(
    data = model$final_model_data,
    model = model
  )
}