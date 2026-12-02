#' Prepare adult non response modelling data
#'
#' Restricts the data to adults and creates the demographic, household and
#' geographic variables used in the adult non response model. Missing values
#' are recoded where required to reproduce the weighting methodology.
#'
#' Variables are only derived where the required source variables are
#' available.
#'
#' @param data A data frame containing the adult interview outcome and
#' available household and individual variables for the non response model.
#' @param sc_flag If true, certain steps will be skipped as they were already 
#' carried out when the adult weight was produced. Default is FALSE.
#'
#' @return The adult data frame with available derived modelling variables
#' added.
#'
shes_prepare_adult_nr_data <- function(data, sc_flag = FALSE) {
  
  # Restrict to adults aged 16 and over ----
  
  if (sc_flag == FALSE) {
  data <- data %>%
    dplyr::filter(age > 15)
  }
  
  # Adult interview outcome ----
  
  if ("iout" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        
        # Treat negative interview outcomes as missing
        iout = ifelse(iout < 0, NA, iout),
        
        # Identify completed adult interviews
        outcp = case_when(
          iout >= 11 & iout <= 21 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  
  # Tenure ----
  
  if ("ownorent" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zownrent = case_when(
          ownorent %in% c(1, 2, -8, -9) ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  
  # Car access ----
  
  if ("car12" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zcar = dplyr::case_when(
          car12 > 0 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  
  # Number of adults ----
  
  if ("nofad" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        xadnum = pmin(nofad, 4)
      )
  }
  
  
  # Marital status ----
  
  if ("marital8" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        marstat = dplyr::case_when(
          marital8 %in% c(1, 2) ~ marital8,
          TRUE ~ 3
        )
      )
  }
  
  
  # Marital and cohabitation groups ----
  
  if (all(c("marstat", "couple") %in% names(data))) {
    
    data <- data %>%
      dplyr::mutate(
        mcohab = dplyr::case_when(
          marstat == 1 & couple %in% c(1, 3) ~ 11,
          marstat == 1 ~ 12,
          marstat == 2 ~ 22,
          marstat == 3 & couple %in% c(1, 3) ~ 31,
          marstat == 3 ~ 32
        )
      )
  }
  
  
  # Urban rural classification ----
  
  if ("dz11_urbrur2020" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        urban = dplyr::case_when(
          dz11_urbrur2020 >= 1 &
            dz11_urbrur2020 <= 4 ~ 1,
          dz11_urbrur2020 >= 5 &
            dz11_urbrur2020 <= 6 ~ 0
        )
      )
  }
  
  
  # PASSM ----
  
  if ("passm" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        passm = dplyr::case_when(
          is.na(passm) ~ 2,
          passm %in% c(-8, -9) ~ 2,
          TRUE ~ passm
        )
      )
  }
  
  
  
  # Eating together ----
  
  if ("eattog" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        eattog = dplyr::case_when(
          is.na(eattog) ~ 5,
          eattog < 0 ~ 5,
          TRUE ~ eattog
        )
      )
  }
  
  
  # Age and sex groups ----
  
  if (sc_flag == FALSE) {
    if ("sex" %in% names(data)) {
      
      data <- data %>%
        shes_create_agesex(
          age_col = age
        )
    }
  }
  
  
  return(data)
}
