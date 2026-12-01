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
  connection <- DatabaseConnector::connect(connection_details)
}
test_connection()

output_dir <- Sys.getenv("OUTPUT_DIR", unset = tempdir())
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
writeLines("database connection succeeded", file.path(output_dir, "db-connectivity-test.txt"))
