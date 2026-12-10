required_env <- c(
  "OMOP_DBMS",
  "OMOP_DB_HOST",
  "OMOP_DB_PORT",
  "OMOP_DB_NAME",
  "OMOP_DB_USER"
)
missing_env <- required_env[!nzchar(Sys.getenv(required_env))]
if (length(missing_env)) {
  stop("Missing setup test environment values: ", paste(missing_env, collapse = ", "))
}

dbms <- tolower(trimws(Sys.getenv("OMOP_DBMS")))
host <- Sys.getenv("OMOP_DB_HOST")
port <- as.integer(Sys.getenv("OMOP_DB_PORT"))
dbname <- Sys.getenv("OMOP_DB_NAME")
user <- Sys.getenv("OMOP_DB_USER")
password <- Sys.getenv("OMOP_DB_PASS")
jdbc_path <- Sys.getenv("OMOP_JDBC_PATH")
if (!nzchar(jdbc_path)) {
  jdbc_path <- Sys.getenv("DATABASECONNECTOR_JAR_FOLDER")
}

has_jdbc_driver <- nzchar(jdbc_path) &&
  dir.exists(jdbc_path) &&
  length(list.files(jdbc_path, pattern = "\\.jar$", recursive = TRUE)) > 0L
auto_download <- tolower(Sys.getenv("NEP_SETUP_AUTO_DOWNLOAD_JDBC", "false")) %in%
  c("1", "true", "yes", "on")
if (!has_jdbc_driver && auto_download) {
  if (!nzchar(jdbc_path)) {
    jdbc_path <- file.path(tempdir(), "nep-setup-test-jdbc")
  }
  dir.create(jdbc_path, recursive = TRUE, showWarnings = FALSE)
  DatabaseConnector::downloadJdbcDrivers(dbms, pathToDriver = jdbc_path)
  has_jdbc_driver <- length(list.files(jdbc_path, pattern = "\\.jar$", recursive = TRUE)) > 0L
}
if (!has_jdbc_driver) {
  stop("No JDBC driver JAR found in the selected runtime or configured JDBC directory.")
}

diagnose_postgresql_connection <- function() {
  driver_jars <- list.files(
    jdbc_path,
    pattern = "^postgresql-.*\\.jar$",
    recursive = TRUE,
    full.names = TRUE
  )
  if (!length(driver_jars)) {
    cat("[DIAGNOSTIC] PostgreSQL JDBC driver JAR was not found for the connection probe.\n", file = stderr())
    return(invisible(FALSE))
  }

  cat(
    sprintf(
      "[DIAGNOSTIC] PostgreSQL target: %s:%d/%s (driver: %s)\n",
      host,
      port,
      dbname,
      basename(driver_jars[[1]])
    ),
    file = stderr()
  )

  tryCatch({
    rJava::.jinit()
    rJava::.jaddClassPath(driver_jars[[1]])
    driver <- rJava::.jnew("org.postgresql.Driver")
    properties <- rJava::.jnew("java/util/Properties")
    rJava::.jcall(properties, "Ljava/lang/Object;", "setProperty", "user", user)
    rJava::.jcall(properties, "Ljava/lang/Object;", "setProperty", "password", password)

    jdbc_url <- sprintf("jdbc:postgresql://%s:%d/%s", host, port, dbname)
    connection <- rJava::.jcall(
      driver,
      "Ljava/sql/Connection;",
      "connect",
      jdbc_url,
      properties,
      check = FALSE
    )
    java_exception <- rJava::.jgetEx(clear = FALSE)

    if (!is.null(java_exception)) {
      sql_state <- rJava::.jcall(java_exception, "S", "getSQLState", check = FALSE)
      error_code <- rJava::.jcall(java_exception, "I", "getErrorCode", check = FALSE)
      cat(
        sprintf(
          "[DIAGNOSTIC] JDBC SQLState: %s; vendor error code: %s\n",
          if (is.null(sql_state)) "<unavailable>" else sql_state,
          error_code
        ),
        "[DIAGNOSTIC] Full JDBC exception and cause chain:\n",
        file = stderr(),
        sep = ""
      )
      rJava::.jcall(java_exception, "V", "printStackTrace", check = FALSE)
      rJava::.jclear()
      return(invisible(FALSE))
    }

    if (is.null(connection) || rJava::is.jnull(connection)) {
      cat(
        "[DIAGNOSTIC] PostgreSQL JDBC driver returned no connection and no Java exception.\n",
        file = stderr()
      )
      return(invisible(FALSE))
    }

    rJava::.jcall(connection, "V", "close")
    cat("[DIAGNOSTIC] Direct PostgreSQL JDBC probe succeeded.\n", file = stderr())
    invisible(TRUE)
  }, error = function(error) {
    cat(
      sprintf("[DIAGNOSTIC] JDBC probe could not run: %s\n", conditionMessage(error)),
      file = stderr()
    )
    invisible(FALSE)
  })
}

test_connection <- function() {
  connection <- NULL
  on.exit(if (!is.null(connection)) DatabaseConnector::disconnect(connection), add = TRUE)

  connection_details <- DatabaseConnector::createConnectionDetails(
    dbms = dbms,
    server = paste0(host, "/", dbname),
    user = user,
    password = password,
    port = port,
    pathToDriver = jdbc_path
  )
  connection <- tryCatch(
    DatabaseConnector::connect(connection_details),
    error = function(error) {
      cat(
        sprintf(
          "[ERROR] DatabaseConnector connection failed for %s:%d/%s: %s\n",
          host,
          port,
          dbname,
          conditionMessage(error)
        ),
        file = stderr()
      )
      if (identical(dbms, "postgresql") &&
          grepl(
            "connection|connect|socket|timed out|timeout|refused|unknown host|no route to host",
            conditionMessage(error),
            ignore.case = TRUE
          )) {
        diagnose_postgresql_connection()
      }
      stop(error)
    }
  )
}
test_connection()

output_dir <- Sys.getenv("OUTPUT_DIR", unset = tempdir())
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
writeLines("database connection succeeded", file.path(output_dir, "db-connectivity-test.txt"))
