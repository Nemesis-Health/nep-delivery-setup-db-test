nep_connection_registry <- function() {
  password <- "username_password"
  list(
    "postgresql" = list(auth = password, required = c("host", "database"), optional = "port", port = 5432L),
    "redshift" = list(auth = password, required = c("host", "database"), optional = "port", port = 5439L),
    "sql server" = list(auth = password, required = c("host", "database"), optional = "port", port = 1433L),
    "synapse" = list(auth = password, required = c("host", "database"), optional = "port", port = 1433L),
    "oracle" = list(auth = password, required = c("host", "service_type", "service"), optional = "port", port = 1521L),
    "iris" = list(auth = password, required = c("host", "namespace"), optional = "port", port = 1972L),
    "snowflake" = list(auth = password, required = "account_host", optional = c("database", "warehouse", "role")),
    "bigquery" = list(auth = "application_default", required = "project_id", optional = "default_dataset")
  )
}

nep_connection_build <- function(profile) {
  if (!is.list(profile) || is.null(names(profile)) ||
      anyNA(names(profile)) || any(!nzchar(names(profile))) || anyDuplicated(names(profile))) {
    stop("Connection profile must be a named list with unique fields", call. = FALSE)
  }
  value <- function(name, required = TRUE) {
    x <- profile[[name]]
    if (is.null(x)) {
      if (required) stop("Missing connection field: ", name, call. = FALSE)
      return(NULL)
    }
    if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(x) ||
        !identical(x, trimws(x)) || grepl("[[:cntrl:]\u2028\u2029]", x)) {
      stop("Invalid connection field: ", name, call. = FALSE)
    }
    x
  }

  dbms <- value("dbms")
  registry <- nep_connection_registry()
  entry <- registry[[dbms]]
  if (is.null(entry)) {
    deferred <- c("spark", "duckdb", "sqlite", "sqlite extended", "hive", "impala", "netezza", "pdw")
    if (dbms %in% deferred) stop("Connection builder not yet implemented for DBMS: ", dbms, call. = FALSE)
    stop("Unknown DBMS: ", dbms, call. = FALSE)
  }
  auth <- value("auth_method")
  if (!identical(auth, entry$auth)) {
    stop("Unsupported authentication method for ", dbms, ": ", auth, call. = FALSE)
  }
  unknown <- setdiff(names(profile), c("dbms", "auth_method", entry$required, entry$optional))
  if (length(unknown)) stop("Unsupported connection field: ", paste(unknown, collapse = ", "), call. = FALSE)
  for (name in entry$required) value(name)
  for (name in setdiff(entry$optional, "port")) value(name, required = FALSE)

  host <- function(name) {
    x <- value(name)
    if (!grepl("^[A-Za-z0-9._-]+$", x) && !grepl("^\\[[0-9A-Fa-f:.]+\\]$", x)) {
      stop("Invalid connection host: ", name, call. = FALSE)
    }
    x
  }
  identifier <- function(name, allow_space = FALSE, allow_colon = TRUE) {
    x <- value(name)
    if (grepl("[/;?&#=%{}\\\\]", x) ||
        (!allow_space && grepl("[[:space:]]", x)) ||
        (!allow_colon && grepl(":", x, fixed = TRUE))) {
      stop("Unsafe delimiter in connection field: ", name, call. = FALSE)
    }
    x
  }
  port <- function() {
    x <- profile$port
    if (is.null(x)) return(entry$port)
    if (length(x) != 1L || is.na(x) ||
        !(is.character(x) || is.numeric(x)) ||
        !grepl("^[0-9]+$", as.character(x))) {
      stop("Port must be an integer between 1 and 65535", call. = FALSE)
    }
    number <- suppressWarnings(as.numeric(x))
    if (!is.finite(number) || number < 1 || number > 65535) {
      stop("Port must be an integer between 1 and 65535", call. = FALSE)
    }
    as.integer(number)
  }

  connection_string <- switch(
    dbms,
    "postgresql" = paste0("jdbc:postgresql://", host("host"), ":", port(), "/", identifier("database")),
    "redshift" = paste0("jdbc:redshift://", host("host"), ":", port(), "/", identifier("database")),
    "sql server" =, "synapse" = paste0("jdbc:sqlserver://", host("host"), ":", port(), ";databaseName=", identifier("database", allow_space = TRUE)),
    "oracle" = {
      service_type <- value("service_type")
      if (!service_type %in% c("service_name", "sid")) stop("Invalid Oracle service_type", call. = FALSE)
      if (service_type == "service_name") {
        paste0("jdbc:oracle:thin:@//", host("host"), ":", port(), "/", identifier("service", allow_colon = FALSE))
      } else {
        paste0("jdbc:oracle:thin:@", host("host"), ":", port(), ":", identifier("service", allow_colon = FALSE))
      }
    },
    "iris" = paste0("jdbc:IRIS://", host("host"), ":", port(), "/", identifier("namespace")),
    "snowflake" = {
      fields <- c(database = "db", warehouse = "warehouse", role = "role")
      fields <- fields[vapply(names(fields), function(name) !is.null(profile[[name]]), logical(1))]
      params <- vapply(names(fields), function(name) {
        paste0(fields[[name]], "=", utils::URLencode(value(name), reserved = TRUE))
      }, character(1))
      paste0("jdbc:snowflake://", host("account_host"), "/", if (length(params)) paste0("?", paste(params, collapse = "&")))
    },
    "bigquery" = {
      project <- value("project_id")
      if (!grepl("^[A-Za-z0-9._:-]+$", project)) stop("Invalid BigQuery project_id", call. = FALSE)
      dataset <- value("default_dataset", required = FALSE)
      if (!is.null(dataset) && !grepl("^[A-Za-z0-9_]+$", dataset)) {
        stop("Invalid BigQuery default_dataset", call. = FALSE)
      }
      paste0(
        "jdbc:bigquery://https://www.googleapis.com/bigquery/v2:443;ProjectId=", project,
        ";OAuthType=3", if (!is.null(dataset)) paste0(";DefaultDataset=", dataset)
      )
    }
  )
  list(dbms = dbms, auth_method = auth, connection_string = connection_string)
}

nep_connection_create_details <- function(profile, path_to_driver, user = NULL, password = NULL) {
  built <- nep_connection_build(profile)
  if (!is.character(path_to_driver) || length(path_to_driver) != 1L ||
      is.na(path_to_driver) || !nzchar(path_to_driver)) {
    stop("A JDBC driver directory is required", call. = FALSE)
  }
  if (built$auth_method == "username_password") {
    if (!is.character(user) || length(user) != 1L || is.na(user) || !nzchar(trimws(user))) {
      stop("A database user is required for username/password authentication", call. = FALSE)
    }
    if (!is.character(password) || length(password) != 1L || is.na(password)) {
      stop("A database password is required; an explicitly empty password is allowed", call. = FALSE)
    }
  } else {
    if (!is.null(user) || !is.null(password)) {
      stop("Application Default Credentials must not include a database user or password", call. = FALSE)
    }
    if (utils::packageVersion("DatabaseConnector") < "8.0.0") {
      stop("BigQuery ADC requires a compatible Google JDBC driver and DatabaseConnector 8 or later", call. = FALSE)
    }
    # DatabaseConnector 8 rejects NULL properties before invoking the ADC-capable driver.
    user <- ""
    password <- ""
  }

  DatabaseConnector::createConnectionDetails(
    dbms = built$dbms, user = user, password = password,
    connectionString = built$connection_string, pathToDriver = path_to_driver
  )
}

nep_connection_read_environment <- function() {
  fields <- c(
    dbms = "OMOP_DBMS", auth_method = "OMOP_DB_AUTH_METHOD", host = "OMOP_DB_HOST",
    port = "OMOP_DB_PORT", database = "OMOP_DB_NAME", service_type = "OMOP_DB_SERVICE_TYPE",
    service = "OMOP_DB_SERVICE", namespace = "OMOP_DB_NAMESPACE",
    account_host = "OMOP_DB_ACCOUNT_HOST", warehouse = "OMOP_DB_WAREHOUSE",
    role = "OMOP_DB_ROLE", project_id = "OMOP_DB_PROJECT_ID",
    default_dataset = "OMOP_DB_DEFAULT_DATASET"
  )
  values <- Sys.getenv(unname(fields), unset = "")
  names(values) <- names(fields)
  profile <- as.list(values[nzchar(values)])
  built <- nep_connection_build(profile)
  expected <- Sys.getenv("OMOP_DB_CONNECTION_STRING", unset = "")
  if (!nzchar(expected) || !identical(expected, built$connection_string)) {
    stop("OMOP_DB_CONNECTION_STRING is missing or does not match the typed connection fields", call. = FALSE)
  }

  credentials <- Sys.getenv(c("OMOP_DB_USER", "OMOP_DB_PASS"), unset = NA_character_)
  user <- if (is.na(credentials[[1]])) NULL else credentials[[1]]
  password <- if (is.na(credentials[[2]])) NULL else credentials[[2]]
  auth_file <- Sys.getenv("OMOP_DB_AUTH_FILE", unset = "")
  if (nzchar(auth_file)) {
    if (built$auth_method != "application_default") {
      stop("OMOP_DB_AUTH_FILE is supported only for Application Default Credentials", call. = FALSE)
    }
    info <- file.info(auth_file)
    if (is.na(info$isdir) || info$isdir || file.access(auth_file, 4L) != 0L) {
      stop("OMOP_DB_AUTH_FILE must refer to an accessible credential file", call. = FALSE)
    }
    auth_file <- normalizePath(auth_file, winslash = "/", mustWork = TRUE)
  }
  list(profile = profile, dbms = built$dbms, user = user, password = password, auth_file = auth_file)
}
