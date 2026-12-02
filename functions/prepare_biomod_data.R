#' Prepare Biomod non response modelling data
#'
#' Restricts the data to adults in the core Biomod sample and creates the
#' health, demographic, behavioural and socioeconomic variables used in the
#' Biomod non response model.
#'
#' Adult non response variables are created using
#' `shes_prepare_adult_nr_data()` before adding Biomod specific variables and
#' recodes. Variables are only derived where the required source variables
#' are available.
#'
#' @param data A data frame containing the individual, household, health and
#' behavioural variables available for the Biomod non response model.
#'
#' @return The Biomod adult data frame with available derived variables added.
#'
shes_prepare_biomod_data <- function(data) {
  
  # Restrict to adults in the core Biomod sample ----
  
  data <- data %>%
    dplyr::filter(
      age > 15,
      samptype == 2
    ) %>%
    shes_prepare_adult_nr_data()
  
  
  # Biomod interview outcome ----
  
  if ("bioout" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        outcbio = dplyr::case_when(
          bioout == 81 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  
  # Car access ----
  
  if ("car12" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zcar = dplyr::case_when(
          car12 > 1 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  
  # Health indicators ----
  
  if ("docnurbp24" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zeverbp = dplyr::case_when(
          docnurbp24 == 1 ~ 1,
          TRUE ~ 0
        ),
        zdocnurbp24 = dplyr::case_when(
          docnurbp24 == 1 ~ 1,
          TRUE ~ 2
        )
      )
  }
  
  if ("bp1" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zeverbp = dplyr::case_when(
          bp1 == 1 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  if ("everbp" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zeverbp = dplyr::case_when(
          everbp == 1 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  if ("longill12" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zlongill = dplyr::case_when(
          longill12 == 1 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  if ("genhelf" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        xgenhelf = dplyr::case_when(
          genhelf == 5 ~ 4,
          genhelf %in% c(-9, -2, -1) ~ 2,
          TRUE ~ genhelf
        )
      )
  }
  
  if ("docstro24" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zdocstro24 = dplyr::case_when(
          docstro24 == 1 ~ 1,
          TRUE ~ 2
        )
      )
  }
  
  
  # Economic activity ----
  
  if ("neconacb" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zemployed = dplyr::case_when(
          neconacb == 1 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  if ("econac12_ind" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zretired = dplyr::case_when(
          econac12_ind == 5 ~ 1,
          TRUE ~ 0
        ),
        zsick = dplyr::case_when(
          econac12_ind == 3 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  
  # Natural teeth ----
  
  if ("natteeth" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        xnatteeth = dplyr::case_when(
          natteeth < 0 ~ 4,
          is.na(natteeth) ~ 4,
          TRUE ~ natteeth
        )
      )
  }
  
  
  # Smoking and physical activity ----
  
  if ("smokenow" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zsmokenow = dplyr::case_when(
          smokenow == 1 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  if ("actrecvig" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zactrecvig = dplyr::case_when(
          actrecvig == 1 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  if ("smokev08" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zsmokev08 = dplyr::case_when(
          smokev08 == 1 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  if ("musstr" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zmusstr = dplyr::case_when(
          is.na(musstr) ~ 0,
          musstr < 0 ~ 0,
          TRUE ~ musstr
        )
      )
  }
  
  
  # Drinking ----
  
  if ("drink" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        zdrink = dplyr::case_when(
          drink == 1 ~ 1,
          TRUE ~ 0
        )
      )
  }
  
  
  # Highest qualification ----
  
  qualification_vars <- c(
    "topqua1",
    "topqua2",
    "topqua3",
    "topqua4",
    "topqua5",
    "topqua6",
    "topqua7",
    "topqua8",
    "topqua9",
    "topqua10",
    "topqua11",
    "topqua12"
  )
  
  if (all(qualification_vars %in% names(data))) {
    
    data <- data %>%
      dplyr::mutate(
        hedqul08 = dplyr::case_when(
          age < 16 ~ -2,
          topqua1 == -1 ~ -1,
          topqua1 == -8 ~ -8,
          topqua1 == -9 ~ -9,
          topqua7 == 1 | topqua8 == 1 | topqua11 == 1 ~ 1,
          topqua6 == 1 | topqua10 == 1 ~ 2,
          topqua4 == 1 | topqua5 == 1 ~ 3,
          topqua2 == 1 | topqua3 == 1 ~ 4,
          topqua9 == 1 | topqua1 == 1 ~ 5,
          topqua12 == 1 ~ 6,
          TRUE ~ NA_real_
        )
      )
  }
  
  # Only create xqual where hedqul08 is available
  if ("hedqul08" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        xqual = dplyr::case_when(
          hedqul08 == 6 ~ 0,
          hedqul08 == 1 ~ 2,
          (hedqul08 >= 2 & hedqul08 <= 5) |
            hedqul08 < 0 |
            is.na(hedqul08) ~ 1,
          TRUE ~ -9
        )
      )
  }
  
  
  # Area classification ----
  
  if ("abarr5" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        abarr5 = dplyr::case_when(
          abarr5 < 0 ~ 1,
          TRUE ~ abarr5
        )
      )
  }
  
  
  # Marital and cohabitation group ----
  
  if ("mcohab" %in% names(data)) {
    
    data <- data %>%
      dplyr::mutate(
        mcohab = dplyr::if_else(
          mcohab == 32,
          31,
          mcohab
        )
      )
  }
  
  # Gardening ----
  
  if ("garden" %in% names(data)) {
    data <- data %>%
      dplyr::mutate(
        zgarden = dplyr::if_else(garden == 1, 1, 0)
      )
  }
  
  # Physical activity ----
  
  if ("actphy" %in% names(data)) {
    data <- data %>%
      dplyr::mutate(
        zactphy = dplyr::if_else(actphy == 1, 1, 0)
      )
  }
  
  # Work ----
  
  if ("work" %in% names(data)) {
    data <- data %>%
      dplyr::mutate(
        zwork = dplyr::if_else(work == 2, 0, 1)
      )
  }
  
  # Housework ----
  
  if ("housewrk" %in% names(data)) {
    data <- data %>%
      dplyr::mutate(
        zhousewrk = dplyr::if_else(housewrk == 2, 0, 1)
      )
  }
  
  
  
  return(data)
}
