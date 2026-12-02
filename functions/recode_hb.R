#' Recode Health Board codes
#'
#' Recodes the Health Board identifier used in the source data to the standard
#' Health Board codes used throughout the SHeS weighting process.
#'
#' @param data A data frame containing `newhbcode`.
#'
#' @returns The input data frame with the recoded Health Board variable
#' `hbcode` added. Unrecognised codes are assigned `NA`.
#'
shes_recode_hb <- function(data) {
  
  data %>%
    dplyr::mutate(
      hbcode = dplyr::case_when(
        newhbcode == 15 ~ 1,
        newhbcode == 16 ~ 2,
        newhbcode == 17 ~ 3,
        newhbcode == 19 ~ 5,
        newhbcode == 20 ~ 6,
        newhbcode == 22 ~ 8,
        newhbcode == 24 ~ 10,
        newhbcode == 25 ~ 11,
        newhbcode == 26 ~ 12,
        newhbcode == 28 ~ 14,
        newhbcode == 29 ~ 4,
        newhbcode == 30 ~ 13,
        newhbcode == 31 ~ 7,
        newhbcode == 32 ~ 9,
        TRUE ~ NA_real_
      )
    )
}