#' Impute missing or invalid ages
#'
#' Imputes ages that are missing or negative using survey-year-specific
#' configured values, relationships to other household members and estimated
#' age group.
#'
#' Existing non-negative ages are retained. The function first looks for a
#' survey-year-specific imputation table. For example, where
#' `survey_year = 2025`, the function uses `imputations$y2025`.
#'
#' Any remaining missing ages are imputed using relationships to household
#' members with known ages:
#'
#' \itemize{
#'   \item Spouses and partners: assume the same age.
#'   \item Siblings and unrelated household members: assume the same age.
#'   \item Children: assume the person is 30 years younger.
#'   \item Parents: assume the person is 30 years older.
#'   \item Grandchildren: assume the person is 60 years younger.
#'   \item Grandparents: assume the person is 60 years older.
#' }
#'
#' The 30 year adjustment represents an assumed one generation gap. The
#' 60 year adjustment represents an assumed two generation gap.
#'
#' Relationship-based ages are constrained using `ageest`, where:
#'
#' \itemize{
#'   \item 1 = under 2
#'   \item 2 = 2 to 15
#'   \item 3 = 16 to 64
#'   \item 4 = 65 and over
#' }
#'
#' Where several household members provide possible ages, relationships are
#' prioritised in the following order:
#'
#' \itemize{
#'   \item Spouse or partner
#'   \item Parent
#'   \item Grandparent
#'   \item Child or grandchild
#'   \item Sibling or unrelated household member
#' }
#'
#' If no relationship-based age can be derived, the median observed age for
#' the relevant `ageest` range is used. The overall observed age median is
#' used as the final fallback.
#'
#' For survey years after 2025, the function checks natural parent and child
#' relationships. It stops if the available ages indicate that a natural
#' parent is less than 14 years older than their natural child.
#'
#' @param data A data frame containing the household identifier, `pserial`,
#' `pers_num`, `age`, `ageest` and relationship variables `r`, `r2` to `r12`.
#' @param household_id Character string giving the household identifier.
#' Defaults to `"serial_n"`.
#' @param person_id Character string giving the person number within the
#' household grid. Defaults to `"pers_num"`.
#' @param imputations Named list of survey-year-specific age imputation tables.
#' Each table must contain `pserial` and `age`. Defaults to
#' `config$age_imputations`.
#' @param survey_year Survey year used to select the relevant imputation table.
#' Defaults to `config$survey_year`.
#'
#' @return The input data with missing or negative ages imputed.
#' `age_original` retains the source age after invalid values have been
#' standardised to missing. `age_imputation_method` records how the final age
#' was obtained.
#'
shes_impute_missing_ages <- function(
    data,
    household_id = "serial_n",
    person_id = "pers_num",
    imputations = config$age_imputations,
    survey_year = config$survey_year
) {
  
  ### 1 - Check required variables ----
  
  required_vars <- c(
    household_id,
    person_id,
    "pserial",
    "age",
    "ageest"
  )
  
  missing_vars <- setdiff(
    required_vars,
    names(data)
  )
  
  if (length(missing_vars) > 0) {
    stop(
      "The following variables are missing from data: ",
      paste(missing_vars, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  
  # Check that survey_year contains one valid numeric year.
  if (
    length(survey_year) != 1 ||
    is.na(survey_year) ||
    !is.numeric(survey_year)
  ) {
    stop(
      "survey_year must contain one valid numeric year.",
      call. = FALSE
    )
  }
  
  # Identify relationship variables r, r2, r3 and so on up to r12.
  relationship_vars <- names(data)[
    grepl(
      "^r([2-9]|1[0-2])?$",
      names(data),
      ignore.case = TRUE
    )
  ]
  
  # Relationship information is not required for the median fallbacks.
  if (length(relationship_vars) == 0) {
    warning(
      "No relationship variables were found. Missing or invalid ages will ",
      "be imputed using configured ages, ageest medians and the overall ",
      "age median.",
      call. = FALSE
    )
  }
  
  
  ### 2 - Define relationship groups ----
  
  # The relationship code describes how the person is related to the other
  # household member.
  classify_relationship <- function(relationship) {
    
    dplyr::case_when(
      
      # Spouse, civil partner, partner or cohabitee
      relationship %in% c(1, 2, 3) ~
        "partner",
      
      # Natural, adopted, foster or step child, or child in law
      relationship %in% c(4, 5, 6, 7, 8) ~
        "child",
      
      # Natural, adoptive, foster or step parent, or parent in law
      relationship %in% c(9, 10, 11, 12, 13) ~
        "parent",
      
      # Natural, half, step, adopted, foster or in law sibling
      relationship %in% c(14, 15, 16, 17, 18, 19) ~
        "same_age",
      
      relationship == 20 ~
        "grandchild",
      
      relationship == 21 ~
        "grandparent",
      
      # Other relative does not identify the generation.
      relationship == 22 ~
        NA_character_,
      
      # Other non-relative
      relationship == 23 ~
        "same_age",
      
      TRUE ~
        NA_character_
    )
  }
  
  
  ### 3 - Define relationship age rules ----
  
  # The 30 year rules represent an assumed one generation gap. The 60 year
  # rules represent an assumed two generation gap.
  derive_relationship_age <- function(
    known_age,
    relationship_group
  ) {
    
    dplyr::case_when(
      relationship_group == "partner" ~ known_age,
      relationship_group == "same_age" ~ known_age,
      relationship_group == "child" ~ known_age - 30,
      relationship_group == "parent" ~ known_age + 30,
      relationship_group == "grandchild" ~ known_age - 60,
      relationship_group == "grandparent" ~ known_age + 60,
      TRUE ~ NA_real_
    )
  }
  
  
  ### 4 - Prepare ages and ageest ranges ----
  
  data <- data %>%
    dplyr::mutate(
      
      # Convert SPSS user missing values to genuine R NAs before removing the
      # haven-labelled class.
      age = as.numeric(
        haven::zap_missing(age)
      ),
      
      ageest = as.numeric(
        haven::zap_missing(ageest)
      ),
      
      !!person_id := as.numeric(
        haven::zap_missing(.data[[person_id]])
      ),
      
      # Treat all negative ages as missing. This includes negative values that
      # were not formally defined as user missing in the source SPSS file.
      age = dplyr::if_else(
        age < 0,
        NA_real_,
        age
      ),
      
      # Retain the source age after SPSS missing values and negative values
      # have been standardised to R NAs. These records require imputation.
      age_original = age,
      
      # Create a character key to support joins where pserial may use
      # different numeric classes in the data and configuration.
      .pserial_key = as.character(pserial),
      
      # Convert ageest into its lower and upper age boundaries.
      ageest_lower = dplyr::case_when(
        ageest == 1 ~ 0,
        ageest == 2 ~ 2,
        ageest == 3 ~ 16,
        ageest == 4 ~ 65,
        TRUE ~ NA_real_
      ),
      
      ageest_upper = dplyr::case_when(
        ageest == 1 ~ 1,
        ageest == 2 ~ 15,
        ageest == 3 ~ 64,
        ageest == 4 ~ Inf,
        TRUE ~ NA_real_
      ),
      
      # Used to select between relationship candidates with equal priority.
      ageest_midpoint = dplyr::case_when(
        ageest == 1 ~ 0.5,
        ageest == 2 ~ 8.5,
        ageest == 3 ~ 40,
        ageest == 4 ~ 75,
        TRUE ~ NA_real_
      ),
      
      # Temporary row identifier used during household processing.
      .row_id = dplyr::row_number()
    )
  
  
  ### 5 - Apply configured age imputations ----
  
  # For example, survey year 2025 uses config$age_imputations$y2025.
  imputation_year <- paste0(
    "y",
    survey_year
  )
  
  if (
    !is.null(imputations) &&
    imputation_year %in% names(imputations)
  ) {
    
    year_imputations <- imputations[[imputation_year]]
    
    required_imputation_vars <- c(
      "pserial",
      "age"
    )
    
    missing_imputation_vars <- setdiff(
      required_imputation_vars,
      names(year_imputations)
    )
    
    if (length(missing_imputation_vars) > 0) {
      stop(
        "The age imputation table for ",
        imputation_year,
        " is missing: ",
        paste(missing_imputation_vars, collapse = ", "),
        ".",
        call. = FALSE
      )
    }
    
    # Each person should have no more than one configured age.
    duplicate_imputations <- year_imputations %>%
      dplyr::count(pserial) %>%
      dplyr::filter(n > 1)
    
    if (nrow(duplicate_imputations) > 0) {
      stop(
        "The age imputation table for ",
        imputation_year,
        " contains duplicate pserial values: ",
        paste(
          duplicate_imputations$pserial,
          collapse = ", "
        ),
        ".",
        call. = FALSE
      )
    }
    
    year_imputations <- year_imputations %>%
      dplyr::transmute(
        .pserial_key = as.character(pserial),
        
        configured_age = as.numeric(
          haven::zap_missing(age)
        ),
        
        # Negative configured ages are invalid and should not be used.
        configured_age = dplyr::if_else(
          configured_age < 0,
          NA_real_,
          configured_age
        )
      )
    
    data <- data %>%
      dplyr::left_join(
        year_imputations,
        by = ".pserial_key"
      ) %>%
      dplyr::mutate(
        
        # Flag records where a configured age is used. Configured values only
        # fill source ages that are missing or were negative.
        age_from_config = is.na(age_original) &
          !is.na(configured_age),
        
        # Apply the configured age before any derived imputation method.
        age = dplyr::coalesce(
          age,
          configured_age
        )
      )
    
  } else {
    
    data <- data %>%
      dplyr::mutate(
        configured_age = NA_real_,
        age_from_config = FALSE
      )
  }
  
  
  ### 6 - Calculate fallback medians ----
  
  # Calculate ageest medians from observed source ages only. Configured and
  # subsequently derived ages are not included in the median calculations.
  #
  # Observed ages are assigned to the ranges represented by ageest:
  #
  # 1 = under 2
  # 2 = 2 to 15
  # 3 = 16 to 64
  # 4 = 65 and over
  ageest_medians <- data %>%
    dplyr::filter(
      !is.na(age_original)
    ) %>%
    dplyr::transmute(
      age = age_original,
      
      ageest = dplyr::case_when(
        age < 2 ~ 1,
        age >= 2 & age <= 15 ~ 2,
        age >= 16 & age <= 64 ~ 3,
        age >= 65 ~ 4,
        TRUE ~ NA_real_
      )
    ) %>%
    dplyr::filter(
      !is.na(ageest)
    ) %>%
    dplyr::group_by(ageest) %>%
    dplyr::summarise(
      ageest_median = as.numeric(
        stats::median(
          age,
          na.rm = TRUE
        )
      ),
      .groups = "drop"
    )
  
  # The overall median is the final fallback and is also calculated from
  # observed source ages only.
  overall_median <- if (all(is.na(data$age_original))) {
    
    NA_real_
    
  } else {
    
    as.numeric(
      stats::median(
        data$age_original,
        na.rm = TRUE
      )
    )
  }
  
  
  ### 7 - Reshape household relationship information ----
  
  if (length(relationship_vars) > 0) {
    
    # Convert r, r2 to r12 from wide to long format so each relationship can
    # be assessed separately.
    relationship_data <- data %>%
      dplyr::select(
        .row_id,
        dplyr::all_of(relationship_vars)
      ) %>%
      dplyr::mutate(
        dplyr::across(
          dplyr::all_of(relationship_vars),
          ~ as.numeric(
            haven::zap_missing(.x)
          )
        )
      ) %>%
      tidyr::pivot_longer(
        cols = dplyr::all_of(relationship_vars),
        names_to = "relationship_variable",
        values_to = "relationship"
      ) %>%
      dplyr::mutate(
        relationship_variable = tolower(
          relationship_variable
        ),
        
        # r describes the relationship to person 1. r2 describes the
        # relationship to person 2, and so on.
        relationship_person = dplyr::case_when(
          relationship_variable == "r" ~ 1,
          
          TRUE ~ suppressWarnings(
            as.numeric(
              sub(
                "^r",
                "",
                relationship_variable
              )
            )
          )
        )
      )
    
  } else {
    
    relationship_data <- tibble::tibble(
      .row_id = integer(),
      relationship_variable = character(),
      relationship = numeric(),
      relationship_person = numeric()
    )
  }
  
  
  ### 8 - Check natural parent and child age differences ----
  
  # From 2026 onwards, check that a natural parent is at least 14 years older
  # than their natural child.
  #
  # Code 4 means the current person is the natural child of the related person.
  # Code 9 means the current person is the natural parent of the related person.
  if (survey_year > 2025) {
    
    available_age_records <- data %>%
      dplyr::filter(
        !is.na(age)
      ) %>%
      dplyr::transmute(
        !!household_id := .data[[household_id]],
        relationship_person = .data[[person_id]],
        related_pserial = pserial,
        related_age = age
      )
    
    parent_child_check <- data %>%
      dplyr::filter(
        !is.na(age)
      ) %>%
      dplyr::transmute(
        .row_id,
        !!household_id := .data[[household_id]],
        pserial,
        person_number = .data[[person_id]],
        person_age = age
      ) %>%
      dplyr::inner_join(
        relationship_data %>%
          dplyr::filter(
            relationship %in% c(4, 9)
          ) %>%
          dplyr::select(
            .row_id,
            relationship_person,
            relationship
          ),
        by = ".row_id"
      ) %>%
      dplyr::inner_join(
        available_age_records,
        by = c(
          household_id,
          "relationship_person"
        )
      ) %>%
      dplyr::mutate(
        
        # Code 4: current person is the child.
        # Code 9: current person is the parent.
        parent_age = dplyr::case_when(
          relationship == 4 ~ related_age,
          relationship == 9 ~ person_age,
          TRUE ~ NA_real_
        ),
        
        child_age = dplyr::case_when(
          relationship == 4 ~ person_age,
          relationship == 9 ~ related_age,
          TRUE ~ NA_real_
        ),
        
        age_difference = parent_age - child_age
      ) %>%
      dplyr::filter(
        !is.na(age_difference),
        age_difference < 14
      )
    
    if (nrow(parent_child_check) > 0) {
      
      failed_pairs <- parent_child_check %>%
        dplyr::transmute(
          pair = paste0(
            "pserial ",
            pserial,
            " and ",
            related_pserial,
            " (parent age ",
            parent_age,
            ", child age ",
            child_age,
            ")"
          )
        ) %>%
        dplyr::distinct() %>%
        dplyr::pull(pair)
      
      stop(
        "Natural parent and child age check failed. The parent must be at ",
        "least 14 years older than the child. Check: ",
        paste(
          failed_pairs,
          collapse = "; "
        ),
        ".",
        call. = FALSE
      )
    }
  }
  
  
  ### 9 - Identify outstanding ages and possible donors ----
  
  # Configured ages have already been applied. This therefore contains only
  # records whose ages remain missing.
  missing_age_records <- data %>%
    dplyr::filter(
      is.na(age)
    )
  
  # Observed and configured ages can act as relationship donors.
  known_age_records <- data %>%
    dplyr::filter(
      !is.na(age)
    ) %>%
    dplyr::transmute(
      !!household_id := .data[[household_id]],
      relationship_person = .data[[person_id]],
      known_pserial = pserial,
      known_age = age
    )
  
  
  ### 10 - Create relationship based age candidates ----
  
  # Match each outstanding record to every household member whose age is
  # known. The many-to-many relationship is intentional.
  age_candidates <- missing_age_records %>%
    dplyr::inner_join(
      known_age_records,
      by = household_id,
      relationship = "many-to-many"
    ) %>%
    
    # Prevent a person from acting as their own donor.
    dplyr::filter(
      .data[[person_id]] != relationship_person
    ) %>%
    
    # Attach the relationship code for each potential donor.
    dplyr::inner_join(
      relationship_data,
      by = c(
        ".row_id",
        "relationship_person"
      )
    ) %>%
    
    dplyr::mutate(
      relationship_group = classify_relationship(
        relationship
      ),
      
      # Apply the same-age, 30 year or 60 year rule.
      candidate_age = derive_relationship_age(
        known_age,
        relationship_group
      ),
      
      # Do not permit a negative derived age.
      candidate_age = pmax(
        candidate_age,
        0
      ),
      
      # Where a calculated age conflicts with ageest, use the closest
      # boundary of the estimated age range.
      candidate_age = dplyr::case_when(
        !is.na(ageest_lower) &
          candidate_age < ageest_lower ~
          ageest_lower,
        
        !is.na(ageest_upper) &
          candidate_age > ageest_upper ~
          ageest_upper,
        
        TRUE ~
          candidate_age
      ),
      
      # Partners have first priority. Parent information is prioritised over
      # grandparent information, followed by child or grandchild information.
      relationship_priority = dplyr::case_when(
        relationship_group == "partner" ~ 1,
        relationship_group == "parent" ~ 2,
        relationship_group == "grandparent" ~ 3,
        relationship_group == "child" ~ 4,
        relationship_group == "grandchild" ~ 4,
        relationship_group == "same_age" ~ 5,
        TRUE ~ 6
      ),
      
      # For candidates with equal priority, prefer the estimate closest to the
      # midpoint of the reported ageest range.
      distance_from_ageest = dplyr::case_when(
        is.na(ageest_midpoint) ~ 0,
        
        TRUE ~ abs(
          candidate_age - ageest_midpoint
        )
      )
    ) %>%
    dplyr::filter(
      !is.na(candidate_age),
      !is.na(relationship_group)
    )
  
  
  ### 11 - Select the best relationship based age ----
  
  selected_candidates <- age_candidates %>%
    dplyr::arrange(
      .row_id,
      relationship_priority,
      distance_from_ageest,
      relationship_person
    ) %>%
    dplyr::group_by(.row_id) %>%
    dplyr::slice_head(n = 1) %>%
    dplyr::ungroup() %>%
    dplyr::transmute(
      .row_id,
      relationship_age = candidate_age,
      
      relationship_method = paste0(
        "Relationship: ",
        relationship_group,
        " using person ",
        relationship_person
      )
    )
  
  
  ### 12 - Apply the remaining imputation hierarchy ----
  
  data <- data %>%
    dplyr::left_join(
      selected_candidates,
      by = ".row_id"
    ) %>%
    dplyr::left_join(
      ageest_medians,
      by = "ageest"
    ) %>%
    dplyr::mutate(
      relationship_age = as.numeric(
        relationship_age
      ),
      
      ageest_median = as.numeric(
        ageest_median
      ),
      
      # age already contains either an observed or configured age.
      #
      # Outstanding records use:
      # 1. the best relationship based estimate;
      # 2. the median for the relevant ageest range;
      # 3. the overall observed age median.
      age = dplyr::coalesce(
        age,
        relationship_age,
        ageest_median,
        overall_median
      ),
      
      # Ages are required in completed years.
      age = round(age),
      
      # Record the method used to obtain the final age.
      age_imputation_method = dplyr::case_when(
        !is.na(age_original) ~
          "Observed age",
        
        age_from_config ~
          "Configured age imputation",
        
        !is.na(relationship_age) ~
          relationship_method,
        
        !is.na(ageest_median) ~
          "Median observed age for ageest",
        
        !is.na(age) ~
          "Overall median observed age",
        
        TRUE ~
          "Age could not be imputed"
      )
    ) %>%
    
    # Remove temporary processing variables while retaining age_original and
    # age_imputation_method for audit and QA.
    dplyr::select(
      -ageest_lower,
      -ageest_upper,
      -ageest_midpoint,
      -.row_id,
      -.pserial_key,
      -configured_age,
      -age_from_config,
      -relationship_age,
      -relationship_method,
      -ageest_median
    )
  
  
  ### 13 - Report imputation results ----
  
  configured_count <- sum(
    is.na(data$age_original) &
      data$age_imputation_method == "Configured age imputation",
    na.rm = TRUE
  )
  
  imputed_count <- sum(
    is.na(data$age_original) &
      !is.na(data$age)
  )
  
  remaining_invalid <- sum(
    is.na(data$age) |
      data$age < 0
  )
  
  message(
    imputed_count,
    " missing or invalid age",
    ifelse(
      imputed_count == 1,
      " was",
      "s were"
    ),
    " imputed, including ",
    configured_count,
    " from the ",
    imputation_year,
    " configuration."
  )
  
  if (remaining_invalid > 0) {
    warning(
      remaining_invalid,
      " record",
      ifelse(
        remaining_invalid == 1,
        " still has",
        "s still have"
      ),
      " a missing or invalid age.",
      call. = FALSE
    )
  }
  
  return(data)
}
