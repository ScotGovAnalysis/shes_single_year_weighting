#' Create household preweight
#'
#' Combines the design and dwelling weight components to create the household
#' weight entering calibration. The weight is scaled so that the weighted
#' number of household members equals the supplied population total.
#'
#' @param data A data frame containing `w1`, `w2`, `w3`, `nofad`, `nofch`
#' and `nofinf`.
#' @param population Numeric population total used to scale the household
#' preweight.
#'
#' @returns The input data frame with `w3a`, `noftot` and `preweight` added.
#'
shes_create_hh_preweight <- function(data, population) {
  
  data <- data %>%
    
    dplyr::mutate(
      
      # Combine design and dwelling weight components
      w3a = w1 * w2 * w3,
      
      # Calculate total number of people in the household
      noftot = nofad + nofch + nofinf,
      
      # Calculate weighted household population contribution
      weighted_population = noftot * w3a
    )
  
  # Calculate the weighted population total used to scale the entry weight
  total <- sum(data$weighted_population, na.rm = TRUE)
  
  data %>%
    
    dplyr::mutate(preweight = population * w3a / total) %>%
    
    dplyr::select(-weighted_population)
  
}