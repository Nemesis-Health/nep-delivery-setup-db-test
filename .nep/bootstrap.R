local({
  source(".nep/jdbc_driver.R", local = TRUE)
  contract <- Sys.getenv("NEP_CONNECTION_CONTRACT", unset = "")
  if (nzchar(contract) && contract != "profile-v1") {
    stop("Unsupported NEP_CONNECTION_CONTRACT: ", contract, call. = FALSE)
  }
  if (contract == "profile-v1") {
    source(".nep/connection_registry.R", local = TRUE)
    typed <- nep_connection_read_environment()
    dbms <- typed$dbms
  } else {
    required <- c("OMOP_DBMS", "OMOP_DB_HOST", "OMOP_DB_PORT", "OMOP_DB_NAME", "OMOP_DB_USER")
    missing <- required[!nzchar(Sys.getenv(required))]
    if (length(missing)) {
      stop("Missing connection environment values: ", paste(missing, collapse = ", "), call. = FALSE)
    }
    dbms <- tolower(trimws(Sys.getenv("OMOP_DBMS")))
    host <- Sys.getenv("OMOP_DB_HOST")
    database <- Sys.getenv("OMOP_DB_NAME")
    port_text <- Sys.getenv("OMOP_DB_PORT")
    port_number <- suppressWarnings(as.numeric(port_text))
    if (!grepl("^[0-9]+$", port_text) || !is.finite(port_number) ||
        port_number < 1 || port_number > 65535) {
      stop("OMOP_DB_PORT must be an integer between 1 and 65535", call. = FALSE)
    }
    port <- as.integer(port_text)
    user <- Sys.getenv("OMOP_DB_USER")
    password <- Sys.getenv("OMOP_DB_PASS")
  }

  jdbc_path <- Sys.getenv("OMOP_JDBC_PATH")
  if (!nzchar(jdbc_path)) jdbc_path <- Sys.getenv("DATABASECONNECTOR_JAR_FOLDER")
  auto_download <- tolower(Sys.getenv("NEP_SETUP_AUTO_DOWNLOAD_JDBC", "false")) %in%
    c("1", "true", "yes", "on")
  jdbc_path <- nep_resolve_jdbc_driver(
    jdbc_path, dbms, auto_download, utils::packageVersion("DatabaseConnector")
  )
  Sys.setenv(OMOP_JDBC_PATH = jdbc_path)

  if (contract == "profile-v1") {
    connectionDetails <- nep_connection_create_details(
      typed$profile, path_to_driver = jdbc_path, user = typed$user, password = typed$password
    )
    if (nzchar(typed$auth_file)) Sys.setenv(GOOGLE_APPLICATION_CREDENTIALS = typed$auth_file)
  } else {
    connectionDetails <- DatabaseConnector::createConnectionDetails(
      dbms = dbms, server = paste0(host, "/", database), user = user,
      password = password, port = port, pathToDriver = jdbc_path
    )
  }
  assign("connectionDetails", connectionDetails, envir = .GlobalEnv)
})

sys.source("run.R", envir = .GlobalEnv)
