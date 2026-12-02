#' Prepare weighting data for export
#'
#' Retains the identifiers, calibration variables and weight variables required
#' for subsequent weighting stages and final output. The resulting data are
#' ordered by the available household or individual identifier.
#'
#' @param data A data frame containing the calibrated weights and associated
#' weighting variables.
#' @param vars Formula specifying the calibration model. Variables included in
#' the formula are retained in the exported data.
#'
#' @returns A data frame containing the available identifier, calibration
#' variables, supporting weighting variables and all variables beginning with
#' `w` or `shes_`, ordered by `pserial` where available and otherwise
#' `serial_n`.
#'
shes_prepare_for_export <- function(data, vars) {
  
  # Extract variables used in the calibration model
  to_add <- all.vars(vars)
  
  # Select the appropriate identifier
  id_var <- if ("pserial" %in% names(data)) "pserial" else "serial_n"
  
  # Retain variables required for weighting outputs
  data %>%
    dplyr::select(
      dplyr::any_of(c(
        "pserial",
        "serial_n",
        "hbcode",
        "la_code",
        "stype",
        to_add,
        "noftot",
        "nhh"
      )),
      dplyr::starts_with("w"),
      dplyr::any_of("preweight"),
      dplyr::starts_with("shes_")
    ) %>%
    dplyr::arrange(.data[[id_var]])
}