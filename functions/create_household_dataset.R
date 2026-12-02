#' Create household level dataset
#'
#' Collapses person level records to one record per household and sums the
#' male and female age group indicators within each household. Also calculates
#' household size from the survey variables and from the age and sex indicators.
#'
#' @param data A data frame containing household identifiers and characteristics,
#' together with `m1` to `m10` and `f1` to `f10`.
#'
#' @returns A household level data frame containing the summed age and sex
#' indicators and the derived household size variables `size` and `size1`.
#'
shes_create_household_dataset <- function(data) {
  
  data %>%
    
    dplyr::group_by(
      serial_n,
      hbcode,
      la_code,
      nofhh,
      nofdu,
      multisize,
      nofad,
      nofch,
      nofinf,
      samptype
    ) %>%
    
    dplyr::summarise(
      # Sum age and sex indicators within each household
      dplyr::across(
        c(m1:m10, f1:f10),
        ~ sum(.x, na.rm = TRUE)
      ),
      .groups = "drop"
    ) %>%
    
    dplyr::mutate(
      
      # Calculate household size from household composition variables
      size = nofad + nofch + nofinf,
      
      # Calculate household size from the age and sex indicators
      size1 = rowSums(
        dplyr::pick(
          m1:m10,
          f1:f10
        ),
        na.rm = TRUE
      )
    )
}