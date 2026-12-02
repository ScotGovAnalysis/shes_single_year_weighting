#' Create Health Board calibration totals
#'
#' Creates Health Board specific adult, child and total population variables
#' from the household age and sex indicators. Also calculates the total number
#' of household members represented by the age and sex groups.
#'
#' @param data A household level data frame containing `hbcode` and the male
#' age indicators `m1` to `m10` and female age indicators `f1` to `f10`.
#'
#' @returns The input data frame with Health Board specific variables
#' `adult1` to `adult14`, `child1` to `child14` and `total1` to `total14`,
#' together with the household size variable `nhh`.
#'
shes_create_hb_totals <- function(data) {
  
  # Initialise Health Board calibration variables
  for (i in 1:14) {
    data[[paste0("adult", i)]] <- 0L
    data[[paste0("child", i)]] <- 0L
    data[[paste0("total", i)]] <- 0L
  }
  
  # Populate adult, child and total variables for each Health Board
  for (i in 1:14) {
    
    hbi <- data$hbcode == i
    
    data[[paste0("adult", i)]][hbi] <- rowSums(
      data[
        hbi,
        c(
          paste0("m", 4:10),
          paste0("f", 4:10)
        )
      ],
      na.rm = TRUE
    )
    
    data[[paste0("child", i)]][hbi] <- rowSums(
      data[
        hbi,
        c(
          paste0("m", 1:3),
          paste0("f", 1:3)
        )
      ],
      na.rm = TRUE
    )
    
    data[[paste0("total", i)]][hbi] <- rowSums(
      data[
        hbi,
        c(
          paste0("m", 1:10),
          paste0("f", 1:10)
        )
      ],
      na.rm = TRUE
    )
  }
  
  # Calculate total household membership across age and sex groups
  data %>%
    dplyr::mutate(
      nhh = rowSums(
        dplyr::pick(
          dplyr::all_of(c(
            paste0("m", 1:10),
            paste0("f", 1:10)
          ))
        ),
        na.rm = TRUE
      )
    )
}