#' Check weight distribution
#'
#' Calculates summary statistics for a selected weight to support checks of
#' its distribution and scaling.
#'
#' @param data A data frame containing the weight to be checked.
#' @param weight_col Unquoted name of the weight variable to summarise.
#'
#' @returns A one row data frame containing the number of observations, sum,
#' mean, standard deviation and interquartile range of the selected weight.
#'

shes_distribution_check <- function(data, weight_col) {
  
  weight_col <- rlang::ensym(weight_col)
  
  data %>%
    dplyr::ungroup() %>%
    dplyr::summarise(
      count = dplyr::n(),
      sum = sum(!!weight_col, na.rm = TRUE),
      mean = mean(!!weight_col, na.rm = TRUE),
      sd = sd(!!weight_col, na.rm = TRUE),
      IQR = IQR(!!weight_col, na.rm = TRUE)
    )
}