#' Read an Amorphic dataset
#'
#' Installs any required packages, establishes an Amorphic Redshift connection
#' on the first call, reuses that connection for subsequent calls, and reads
#' the requested dataset.
#'
#' @param target_env Amorphic environment. Defaults to "production".
#' @param target_role Amorphic role. Defaults to "Analyst".
#' @param target_domain Domain containing the dataset.
#' @param target_dataset Dataset to read.
#'
#' @return A data frame containing the requested dataset.

shes_read_amorphic_data <- local({
  
  # Private connection retained between function calls
  amorphic_redshift <- NULL
  
  function(
    target_env = "production",
    target_role = "Analyst",
    target_domain = 'ocs2',
    target_dataset
  ) {
    
    # Display immediately when connection setup is required
    if (is.null(amorphic_redshift)) {
      message("Setting up Amorphic connection. This may take a moment...")
    }
    
    
    # Required packages ----
    
    required_packages <- c(
      "RPostgres",
      "DBI",
      "keyring",
      "httr",
      "getPass",
      "jsonlite",
      "dplyr",
      "noctua",
      "paws",
      "devtools",
      "logger",
      "amorphic.sdk.r.v3.2",
      "amorphic.sdk.r.v3.3",
      "amorphic.utils.r"
    )
    
    missing_packages <- required_packages[
      !vapply(
        required_packages,
        requireNamespace,
        FUN.VALUE = logical(1),
        quietly = TRUE
      )
    ]
    
    if (length(missing_packages) > 0) {
      
      message(
        "Installing missing packages: ",
        paste(missing_packages, collapse = ", ")
      )
      
      install.packages(missing_packages)
    }
    
    
    # Check required inputs ----
    
    if (
      missing(target_domain) ||
      length(target_domain) != 1 ||
      is.na(target_domain) ||
      !nzchar(target_domain)
    ) {
      stop("target_domain must be supplied.", call. = FALSE)
    }
    
    if (
      missing(target_dataset) ||
      length(target_dataset) != 1 ||
      is.na(target_dataset) ||
      !nzchar(target_dataset)
    ) {
      stop("target_dataset must be supplied.", call. = FALSE)
    }
    
    
    # Validate domain and dataset names ----
    
    valid_identifier <- function(x) {
      grepl("^[A-Za-z_][A-Za-z0-9_]*$", x)
    }
    
    if (!valid_identifier(target_domain)) {
      stop(
        "target_domain is not a valid database identifier.",
        call. = FALSE
      )
    }
    
    if (!valid_identifier(target_dataset)) {
      stop(
        "target_dataset is not a valid database identifier.",
        call. = FALSE
      )
    }
    
    
    # Establish connection on first call only ----
    
    if (is.null(amorphic_redshift)) {
      
      stored_credentials <-
        amorphic.utils.r::amorphic_auth_list()
      
      credential_is_stored <- function(auth_type) {
        
        expected_service <- paste0(
          "amorphic/",
          target_env,
          "/",
          auth_type,
          "/"
        )
        
        any(
          stored_credentials$role_name == target_role &
            startsWith(
              stored_credentials$service,
              expected_service
            )
        )
      }
      
      
      # Store token credentials if required
      
      if (!credential_is_stored("token")) {
        
        message(
          "No stored token credentials found for ",
          target_role,
          " in ",
          target_env,
          ". Please enter your credentials."
        )
        
        amorphic.utils.r::amorphic_auth_store(
          role_name = target_role,
          env = target_env,
          auth_type = "token"
        )
      }
      
      
      # Refresh credentials after possible update
      
      stored_credentials <-
        amorphic.utils.r::amorphic_auth_list()
      
      
      # Store warehouse credentials if required
      
      if (!credential_is_stored("warehouse")) {
        
        message(
          "No stored warehouse credentials found for ",
          target_role,
          " in ",
          target_env,
          ". Please enter your credentials."
        )
        
        amorphic.utils.r::amorphic_auth_store(
          role_name = target_role,
          env = target_env,
          auth_type = "warehouse"
        )
      }
      
      
      # Create authenticated client
      
      token_payload <-
        amorphic.utils.r::amorphic_auth_get(
          role_name = target_role,
          env = target_env,
          auth_type = "token"
        )
      
      amorphic_client <-
        amorphic.utils.r::amorphic_client(
          cred_payload = token_payload,
          allow_fallback = TRUE,
          log_level = "ERROR"
        )
      
      
      # Retrieve warehouse credentials
      
      warehouse_credentials <-
        amorphic.utils.r::amorphic_auth_get(
          role_name = target_role,
          env = target_env,
          auth_type = "warehouse"
        )
      
      
      # Create and retain the Redshift connection
      
      amorphic_redshift <<-
        amorphic.utils.r::amorphic_wh_redshift_conn(
          creds = warehouse_credentials,
          client = amorphic_client
        )
      
      message("Redshift connection established.")
    }
    
    
    # Read dataset ----
    
    sql_query <- sprintf(
      "SELECT * FROM %s.%s",
      target_domain,
      target_dataset
    )
    
    message(
      "Reading ",
      target_domain,
      ".",
      target_dataset,
      " from ",
      target_env,
      " environment."
    )
    
    result <- amorphic_redshift$get_query(sql_query)
    
    message("Dataset read successfully from amorphic.")
    
    return(result)
  }
})

