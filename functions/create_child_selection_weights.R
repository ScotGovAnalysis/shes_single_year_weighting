#' Create child selection weights
#'
#' Creates the within household child selection weight and combines it with
#' the existing design and dwelling weight components to produce the child
#' weight entering calibration.
#'
#' @param data A data frame containing `chnum` and the `w1`, `w2` and `w3`
#' weight components.
#'
#' @returns The input data frame with `cselwt_untrim`, `w4` and `prechildwt`
#' added.
#'
shes_create_child_selection_weights <- function(data) {
  
  data %>%
    
    dplyr::mutate(
      
      # Calculate and trim the within household child selection adjustment
      cselwt_untrim = pmax(1, chnum / 2),
      
      w4 = pmin(cselwt_untrim, 3),
      
      # Combine weight components to create the child entry weight
      prechildwt = w1 * w2 * w3 * w4
    )
}