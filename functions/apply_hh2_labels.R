#' Apply Health Board labels
#'
#' Applies descriptive Health Board labels to a numeric Health Board grouping
#' variable. Includes labels for standard Health Boards, combined age sex
#' groups used in weighting, and the "Other" category.
#'
#' @param data A data frame containing the Health Board variable to label.
#' @param var Unquoted name of the variable to label. Defaults to `hh2`.
#'
#' @returns The input data frame with the selected variable replaced by its
#' labelled character values.
#'
shes_apply_hh2_labels <- function(data, var = hh2) {
  
  hh2_labels <- c(
    
    "1"  = "Ayrshire & Arran",
    "2"  = "Borders",
    "3"  = "Dumfries & Galloway",
    "4"  = "Fife",
    "5"  = "Forth Valley",
    "6"  = "Grampian",
    "7"  = "Greater Glasgow & Clyde",
    "8"  = "Highland",
    "9"  = "Lanarkshire",
    "10" = "Lothian",
    "11" = "Orkney",
    "12" = "Shetland",
    "13" = "Tayside",
    "14" = "Western Isles",
    
    "20" = "Greater Glasgow & ClydeMale45",
    "21" = "Greater Glasgow & ClydeMale6",
    "22" = "Greater Glasgow & ClydeMale7",
    "23" = "Greater Glasgow & ClydeMale8",
    "24" = "Greater Glasgow & ClydeMale910",
    "25" = "Greater Glasgow & ClydeFemale45",
    "26" = "Greater Glasgow & ClydeFemale6",
    "27" = "Greater Glasgow & ClydeFemale7",
    "28" = "Greater Glasgow & ClydeFemale8",
    "29" = "Greater Glasgow & ClydeFemale910",
    
    "91" = "Other"
  )
  
  data %>%
    dplyr::mutate(
      {{ var }} := hh2_labels[
        as.character({{ var }})
      ]
    )
}