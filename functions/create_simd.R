#' Create SIMD quintile variables
#'
#' Creates SIMD quintile groups from the SIMD 2020 rank and corresponding
#' indicator variables used in calibration. Also identifies records within
#' the 15% most deprived data zones.
#'
#' @param data A data frame containing `simd20rank`.
#'
#' @returns The input data frame with `simdq`, `simdq1tot` to `simdq5tot`,
#' and `simd15` added.
#'
shes_create_simd <- function(data) {
  
  data %>%
    
    dplyr::mutate(
      
      # Assign SIMD quintile from the SIMD 2020 rank
      simdq = dplyr::case_when(
        simd20rank <= 1395 ~ 1,
        simd20rank <= 2790 ~ 2,
        simd20rank <= 4185 ~ 3,
        simd20rank <= 5580 ~ 4,
        simd20rank > 5580 ~ 5,
        TRUE ~ NA_real_
      ),
      
      # Create SIMD quintile indicators for calibration
      simdq1tot = as.integer(simdq == 1),
      simdq2tot = as.integer(simdq == 2),
      simdq3tot = as.integer(simdq == 3),
      simdq4tot = as.integer(simdq == 4),
      simdq5tot = as.integer(simdq == 5),
      
      # Identify the 15% most deprived data zones
      simd15 = dplyr::if_else(simd20rank < 1047, 1, 0)
    )
}