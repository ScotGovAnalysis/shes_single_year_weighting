#' Create HH2 calibration variable
#'
#' Creates the `hh2` variable used in calibration. Greater Glasgow and Clyde
#' is split into age and sex groups, while all other records retain their
#' Health Board code.
#'
#' @param data A data frame containing `hbcode` and `agesex`.
#'
#' @returns The input data frame with the `hh2` calibration variable added.
#'
shes_create_hh2 <- function(data) {
  
  data %>%
    
    dplyr::mutate(
      
      # Split Greater Glasgow and Clyde by age and sex
      hh2 = dplyr::case_when(
        
        hbcode == 7 & agesex %in% c("Male4", "Male5")      ~ "20",
        hbcode == 7 & agesex == "Male6"                    ~ "21",
        hbcode == 7 & agesex == "Male7"                    ~ "22",
        hbcode == 7 & agesex == "Male8"                    ~ "23",
        hbcode == 7 & agesex %in% c("Male9", "Male10")     ~ "24",
        
        hbcode == 7 & agesex %in% c("Female4", "Female5")  ~ "25",
        hbcode == 7 & agesex == "Female6"                  ~ "26",
        hbcode == 7 & agesex == "Female7"                  ~ "27",
        hbcode == 7 & agesex == "Female8"                  ~ "28",
        hbcode == 7 & agesex %in% c("Female9", "Female10") ~ "29",
        
        # Retain Health Board code for all other records
        TRUE ~ as.character(hbcode)
      )
    )
}