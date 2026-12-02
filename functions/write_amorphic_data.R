#' Establish and reuse an Amorphic connection
#'
#' Establishes an authenticated Amorphic client and Redshift connection on
#' the first call and reuses them for subsequent calls.
#'
#' @param target_env Amorphic environment. Defaults to `"production"`.
#' @param target_role Amorphic role. Defaults to `"Analyst"`.
#'
#' @return A list containing the authenticated Amorphic client and Redshift
#' connection.
#'
shes_amorphic_connection <- local({
  
  # Private objects retained between function calls
  amorphic_client <- NULL
  amorphic_redshift <- NULL
  
  function(
    target_env = "production",
    target_role = "Analyst"
  ) {
    
    # Return the existing connection immediately where one has already been
    # established during the current R session
    if (!is.null(amorphic_client) && !is.null(amorphic_redshift)) {
      return(
        list(
          client = amorphic_client,
          redshift = amorphic_redshift
        )
      )
    }
    
    message("Setting up Amorphic connection. This may take a moment...")
    
    
    ### 1 - Required packages ----
    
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
    
    
    ### 2 - Check stored credentials ----
    
    stored_credentials <- amorphic.utils.r::amorphic_auth_list()
    
    credential_is_stored <- function(auth_type) {
      expected_service <- paste0(
        "amorphic/", target_env, "/", auth_type, "/"
      )
      
      any(
        stored_credentials$role_name == target_role &
          startsWith(stored_credentials$service, expected_service)
      )
    }
    
    
    ### 3 - Store token credentials if required ----
    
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
    
    # Refresh credentials after any update
    stored_credentials <- amorphic.utils.r::amorphic_auth_list()
    
    
    ### 4 - Store warehouse credentials if required ----
    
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
    
    
    ### 5 - Create authenticated client ----
    
    token_payload <- amorphic.utils.r::amorphic_auth_get(
      role_name = target_role,
      env = target_env,
      auth_type = "token"
    )
    
    amorphic_client <<- amorphic.utils.r::amorphic_client(
      cred_payload = token_payload,
      allow_fallback = TRUE,
      log_level = "ERROR"
    )
    
    
    ### 6 - Create Redshift connection ----
    
    warehouse_credentials <- amorphic.utils.r::amorphic_auth_get(
      role_name = target_role,
      env = target_env,
      auth_type = "warehouse"
    )
    
    amorphic_redshift <<- amorphic.utils.r::amorphic_wh_redshift_conn(
      creds = warehouse_credentials,
      client = amorphic_client
    )
    
    message("Amorphic connection established.")
    
    list(
      client = amorphic_client,
      redshift = amorphic_redshift
    )
  }
})
