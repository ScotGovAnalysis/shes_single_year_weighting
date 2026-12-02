#' Create dwelling selection weights
#'
#' Creates household and dwelling selection weight components to account for
#' multiple households and dwelling units at sampled addresses. The adjustments
#' are bounded to limit extreme selection weights.
#'
#' @param data A data frame containing `nofhh`, `nofdu` and `multisize`.
#'
#' @returns The input data frame with `multisize`, `w2` and `w3` added or
#' updated.
#'
shes_create_dwelling_weights <- function(data) {
  
  data %>%
    
    dplyr::mutate(
      
      # Ensure multiple occupancy size is numeric
      multisize = as.numeric(multisize),
      
      # Account for multiple households, capped at three
      w3 = pmin(nofhh, 3),
      
      # Account for multiple dwelling units
      w2 = dplyr::case_when(
        nofdu > 2 ~ nofdu / multisize,
        TRUE ~ 1
      ),
      
      # Restrict the dwelling adjustment to between 0.67 and 3
      w2 = pmin(w2, 3),
      w2 = pmax(w2, 0.67)
    )
}