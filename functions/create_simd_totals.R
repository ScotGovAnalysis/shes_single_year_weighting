#' Create SIMD calibration totals
#'
#' Creates household level indicators for SIMD15 status and SIMD quintile
#' groups used in household weight calibration. Each indicator is weighted
#' by the number of people in the household.
#'
#' @param data A data frame containing `simd15`, `simdq` and `nhh`.
#'
#' @returns The input data frame with `simd15tot`, `nsimd15tot` and
#' `simdq1tot` to `simdq5tot` added.
#'

shes_create_simd_totals <- function(data) {
  
  data <- data %>%
    
    dplyr::mutate(
      
      # Create SIMD15 and non SIMD15 household totals
      simd15tot = dplyr::if_else(
        simd15 == 1,
        nhh,
        0
      ),
      nsimd15tot = dplyr::if_else(
        simd15 == 0,
        nhh,
        0
      )
    )
  
  # Create household totals for each SIMD quintile
  for (i in 1:5) {
    data[[paste0("simdq", i, "tot")]] <- ifelse(
      data$simdq == i,
      data$nhh,
      0
    )
  }
  
  data
}