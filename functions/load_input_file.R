#' Load an input file
#'
#' Imports a survey input file and returns it as a data frame. Supports SAS,
#' SPSS, CSV and RDS files. Column names are converted to lower case after
#' import to provide consistent variable names across input formats.
#'
#' @param file Character string containing the path to the file to import.
#' Supported file types are `.sas7bdat`, `.sav`, `.csv` and `.RDS`.
#'
#' @returns A data frame containing the imported data with lower case column
#' names.
#'
#' @examples
#' \dontrun{
#' household <- shes_load_input_file("data/household.sas7bdat")
#' totals <- shes_load_input_file("data/totals.csv")
#' }
#'
shes_load_input_file <- function(file) {
  
  # Import according to file type
  data <- if (grepl("\\.sas7bdat$", file, ignore.case = TRUE)) {
    
    haven::read_sas(file)
    
  } else if (grepl("\\.sav$", file, ignore.case = TRUE)) {
    
    haven::read_sav(
      file,
      user_na = TRUE
    )
    
  } else if (grepl("\\.csv$", file, ignore.case = TRUE)) {
    
    data.table::fread(file) %>%
      tibble::as_tibble()
    
  } else if (grepl("\\.RDS$", file, ignore.case = TRUE)) {
    
    readRDS(file)
    
  } else if (grepl("^[A-Za-z_][A-Za-z0-9_]*\\.[A-Za-z_][A-Za-z0-9_]*$", file)) {
    
    amorphic_parts <- strsplit(
      file,
      "\\."
    )[[1]]
    
    shes_read_amorphic_data(
      target_domain = amorphic_parts[1],
      target_dataset = amorphic_parts[2]
    )
    
  } else {
    
    stop(
      "Unsupported input. Supply a .sas7bdat, .sav, .csv or .RDS file, or an Amorphic dataset as 'domain.dataset'.",
      call. = FALSE
    )
  }
  
  # Standardise variable names across input files
  data %>%
    dplyr::rename_with(tolower)
}
