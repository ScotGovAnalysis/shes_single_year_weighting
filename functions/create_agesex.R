#' Create age and sex groups
#'
#' Creates the standard age and sex grouping variable used throughout the
#' SHeS weighting process. Age is grouped into ten categories separately
#' for males and females.
#'
#' @param data A data frame containing the sex and age variables.
#' @param age_col Unquoted name of the age variable to use when creating the
#' age and sex groups.
#'
#' @returns The input data frame with an `agesex` variable containing the
#' derived age and sex group.
#'
shes_create_agesex <- function(data, age_col) {
  
  data %>%
    dplyr::mutate(
      agesex = dplyr::case_when(
        
        sex == 2 & {{ age_col }} %in% 0:4   ~ "Female1",
        sex == 2 & {{ age_col }} %in% 5:9   ~ "Female2",
        sex == 2 & {{ age_col }} %in% 10:15 ~ "Female3",
        sex == 2 & {{ age_col }} %in% 16:24 ~ "Female4",
        sex == 2 & {{ age_col }} %in% 25:34 ~ "Female5",
        sex == 2 & {{ age_col }} %in% 35:44 ~ "Female6",
        sex == 2 & {{ age_col }} %in% 45:54 ~ "Female7",
        sex == 2 & {{ age_col }} %in% 55:64 ~ "Female8",
        sex == 2 & {{ age_col }} %in% 65:74 ~ "Female9",
        sex == 2 & {{ age_col }} >= 75      ~ "Female10",
        
        sex == 1 & {{ age_col }} %in% 0:4   ~ "Male1",
        sex == 1 & {{ age_col }} %in% 5:9   ~ "Male2",
        sex == 1 & {{ age_col }} %in% 10:15 ~ "Male3",
        sex == 1 & {{ age_col }} %in% 16:24 ~ "Male4",
        sex == 1 & {{ age_col }} %in% 25:34 ~ "Male5",
        sex == 1 & {{ age_col }} %in% 35:44 ~ "Male6",
        sex == 1 & {{ age_col }} %in% 45:54 ~ "Male7",
        sex == 1 & {{ age_col }} %in% 55:64 ~ "Male8",
        sex == 1 & {{ age_col }} %in% 65:74 ~ "Male9",
        sex == 1 & {{ age_col }} >= 75      ~ "Male10",
        
        TRUE ~ NA_character_
      )
    )
}