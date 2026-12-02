#' Create design weights
#'
#' Creates local authority level design weights by comparing the number of
#' addresses in the PAF with the number of sampled addresses for the selected
#' sample types.
#'
#' @param sample A data frame containing the survey sample, including `la_code`
#' and `samptype`.
#' @param paf A data frame containing the PAF, including `la_code` and
#' `multiocc`.
#' @param sampfilter Numeric vector identifying the sample types to include when
#' calculating the sampled address counts.
#'
#' @returns The input sample data frame with `sample_count`, `paf_count` and
#' the design weight `w1` added.
#'
shes_create_design_weights <- function(sample, paf, sampfilter) {
  
  # Calculate the number of addresses in the PAF within each local authority
  paf_freq <- paf %>%
    dplyr::group_by(la_code) %>%
    dplyr::summarise(
      paf_count = sum(multiocc, na.rm = TRUE),
      .groups = "drop"
    )
  
  # Calculate the number of sampled addresses within each local authority
  sample_freq <- sample %>%
    dplyr::filter(samptype %in% sampfilter) %>%
    dplyr::group_by(la_code) %>%
    dplyr::summarise(
      sample_count = dplyr::n(),
      .groups = "drop"
    )
  
  # Calculate the local authority selection weight
  selection_weights <- sample_freq %>%
    dplyr::left_join(
      paf_freq,
      by = "la_code"
    ) %>%
    dplyr::mutate(
      w1 = paf_count / sample_count
    )
  
  # Add design weights and underlying counts to the sample data
  sample %>%
    dplyr::left_join(
      selection_weights,
      by = "la_code"
    )
}