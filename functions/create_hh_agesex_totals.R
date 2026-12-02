#' Create household age and sex totals
#'
#' Creates binary age and sex indicators used to calculate household level
#' population totals for calibration. Also creates combined age groups used
#' where individual age groups are too small for calibration.
#'
#' @param data A data frame containing `sex` and `age`.
#'
#' @returns The input data frame with male indicators `m1` to `m10`, female
#' indicators `f1` to `f10`, and combined indicators `m45`, `m910`, `f45`
#' and `f910` added.
#'
shes_create_hh_agesex_totals <- function(data) {
  
  data %>%
    
    dplyr::mutate(
      
      # Create male age group indicators
      m1  = as.integer(sex == 1 & age >= 0 & age <= 4),
      m2  = as.integer(sex == 1 & age >= 5 & age <= 9),
      m3  = as.integer(sex == 1 & age >= 10 & age <= 15),
      m4  = as.integer(sex == 1 & age >= 16 & age <= 24),
      m5  = as.integer(sex == 1 & age >= 25 & age <= 34),
      m6  = as.integer(sex == 1 & age >= 35 & age <= 44),
      m7  = as.integer(sex == 1 & age >= 45 & age <= 54),
      m8  = as.integer(sex == 1 & age >= 55 & age <= 64),
      m9  = as.integer(sex == 1 & age >= 65 & age <= 74),
      m10 = as.integer(sex == 1 & age >= 75),
      
      # Create female age group indicators
      f1  = as.integer(sex == 2 & age >= 0 & age <= 4),
      f2  = as.integer(sex == 2 & age >= 5 & age <= 9),
      f3  = as.integer(sex == 2 & age >= 10 & age <= 15),
      f4  = as.integer(sex == 2 & age >= 16 & age <= 24),
      f5  = as.integer(sex == 2 & age >= 25 & age <= 34),
      f6  = as.integer(sex == 2 & age >= 35 & age <= 44),
      f7  = as.integer(sex == 2 & age >= 45 & age <= 54),
      f8  = as.integer(sex == 2 & age >= 55 & age <= 64),
      f9  = as.integer(sex == 2 & age >= 65 & age <= 74),
      f10 = as.integer(sex == 2 & age >= 75),
      
      # Create combined age group indicators used for calibration
      m45 = m4 + m5,
      m910 = m9 + m10,
      f45 = f4 + f5,
      f910 = f9 + f10
    )
}
