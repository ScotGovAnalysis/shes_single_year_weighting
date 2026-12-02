#########################################################################
# Name of file - 12_compare_historic_weights.R
#
# Type - Reproducible Analytical Pipeline (RAP)
# Written/run on - RStudio Desktop
# Version of R - 4.4.2
#
# Description - Compares the distribution of the final individual weights
# with equivalent weights from the two preceding survey years. Percentiles
# are calculated for each available weight to allow changes in the weight
# distributions between years to be visually assessed.
#
# Outputs - One PDF comparison plot for each weight available in the current
# year and at least one of the two preceding survey years.
#########################################################################

# Clear environment
rm(list = ls())

### 0 - Setup ----

# Load required packages, functions and configuration
source(here::here("scripts", "00_setup.R"))

message("Execute 12_compare_historic_weights script")


### 1 - Import weight files ----

message("Import current and historic weight files")

# Import the final individual weights for the current survey year and the
# equivalent files for the two preceding survey years
current_weights <- shes_load_input_file(
  file.path(config$output_folder, config$output_name_ind)
)

previous_weights <- shes_load_input_file(config$prev1_wt)
previous2_weights <- shes_load_input_file(config$prev2_wt)

# Apply the Scottish Government ggplot theme
sgplot::use_sgplot(quietly = TRUE)

### 2 - Prepare weight distributions ----

message("Prepare weight distributions for comparison")

# Store the current and historic weight datasets in a list so the same
# processing can be applied to each survey year
weight_datasets <- list(
  current = current_weights,
  previous = previous_weights,
  previous2 = previous2_weights
)

# Extract the available weight variables and calculate their distributions
weight_data <- lapply(
  weight_datasets,
  function(data) {
    
    # Identify weight variables using the standard naming convention of a
    # two digit survey year followed by "wt"
    #
    # For example:
    # int25wt
    # cint24wt
    # bio23wt
    weight_vars <- names(data)[
      grepl(
        "[0-9]{2}wt$",
        names(data)
      )
    ]
    
    # Return no data where a survey year contains no weight variables
    if (length(weight_vars) == 0) {
      return(NULL)
    }
    
    # Calculate percentiles for each available weight
    dplyr::bind_rows(
      lapply(
        weight_vars,
        function(var) {
          
          # Remove the two digit survey year to create a common weight name
          # that can be matched across survey years
          #
          # For example:
          # int25wt -> intwt
          # int24wt -> intwt
          weight_name <- sub(
            "[0-9]{2}(?=wt$)",
            "",
            var,
            perl = TRUE
          )
          
          # Extract the two digit survey year from the weight variable name
          year_short <- sub(
            ".*?([0-9]{2})wt$",
            "\\1",
            var
          )
          
          # Convert the two digit year to the full survey year
          year <- paste0(
            "20",
            year_short
          )
          
          # Calculate weight values at each percentile from 0 to 100
          tibble::tibble(
            weight = weight_name,
            year = year,
            percentile = 0:100,
            weight_value = as.numeric(
              stats::quantile(
                data[[var]],
                probs = seq(
                  0,
                  1,
                  by = 0.01
                ),
                na.rm = TRUE
              )
            )
          )
        }
      )
    )
  }
)

# Combine the percentile distributions from all available survey years
weight_data <- dplyr::bind_rows(
  weight_data
)


### 3 - Identify comparable weights ----

message("Identify weights available for historic comparison")

# Count the number of survey years available for each weight
#
# Retain any current weight that is also available in at least one historic
# year. A weight does not need to have been produced in all three years to be
# included in the comparison.
weights_to_compare <- weight_data %>%
  dplyr::distinct(
    weight,
    year
  ) %>%
  dplyr::count(
    weight,
    name = "n_years"
  ) %>%
  dplyr::filter(
    n_years >= 2
  ) %>%
  dplyr::pull(
    weight
  )

# Stop the comparison if no weights are available in at least two years
if (length(weights_to_compare) == 0) {
  stop(
    "No weights were found in at least two survey years.",
    call. = FALSE
  )
}

# Retain only weights that can be compared across survey years
weight_data <- weight_data %>%
  dplyr::filter(
    weight %in% weights_to_compare
  )


### 4 - Create comparison plots ----

message("Create historic weight comparison plots")

# Create a separate percentile distribution plot for each comparable weight
weight_plots <- list()

for (weight_name in weights_to_compare) {
  
  # Select the available survey years for the current weight
  plot_data <- weight_data %>%
    dplyr::filter(
      weight == weight_name
    ) %>%
    dplyr::mutate(
      
      # Order the legend chronologically by survey year
      year = factor(
        year,
        levels = sort(
          unique(year)
        )
      )
    )
  
  # Plot the percentile distribution for each available survey year
  weight_plots[[weight_name]] <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = percentile,
      y = weight_value,
      colour = year
    )
  ) +
    ggplot2::geom_line(
      linewidth = 1
    ) +
    ggplot2::labs(
      title = paste0(
        weight_name,
        " distribution"
      ),
      x = "Percentile",
      y = "Weight",
      colour = "Survey year"
    ) +
    ggplot2::scale_x_continuous(
      breaks = seq(
        0,
        100,
        by = 10
      )
    ) +
    ggplot2::theme_minimal()
}


### 5 - Export comparison plots ----

message("Export historic weight comparison plots")

# Export a separate PDF for each comparable weight
for (weight_name in names(weight_plots)) {
  
  ggplot2::ggsave(
    filename = file.path(
      config$output_folder,
      paste0(
        weight_name,
        "_year_comparison.pdf"
      )
    ),
    plot = weight_plots[[weight_name]],
    width = 8,
    height = 6
  )
}

message("12_compare_historic_weights.R completed successfully")


### END OF SCRIPT ----

# Clear environment
rm(list = ls())