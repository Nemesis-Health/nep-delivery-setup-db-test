nep_jdbc_driver_pattern <- function(dbms, connector_version) {
  switch(
    dbms,
    "postgresql" = "^postgresql-.*\\.jar$",
    "redshift" = "^[Rr]edshift.*\\.jar$",
    "sql server" = "^mssql-jdbc.*\\.jar$|^sqljdbc.*\\.jar$",
    "synapse" = "^mssql-jdbc.*\\.jar$|^sqljdbc.*\\.jar$",
    "oracle" = "^ojdbc.*\\.jar$",
    "snowflake" = "^snowflake-jdbc-.*\\.jar$",
    "bigquery" = if (connector_version >= "8.0.0") {
      "^google-cloud-bigquery-jdbc.*\\.jar$"
    } else {
      "^GoogleBigQueryJDBC42\\.jar$"
    },
    "iris" = "^intersystems-jdbc-.*\\.jar$",
    NULL
  )
}

nep_has_jdbc_driver <- function(path, dbms, connector_version) {
  if (!nzchar(path) || !dir.exists(path)) {
    return(FALSE)
  }
  pattern <- nep_jdbc_driver_pattern(dbms, connector_version)
  files <- list.files(
    path,
    pattern = if (is.null(pattern)) "\\.jar$" else pattern,
    recursive = is.null(pattern),
    full.names = TRUE
  )
  is_dir <- file.info(files)$isdir
  any(!is.na(is_dir) & !is_dir)
}

nep_jdbc_file_sizes <- function(path) {
  files <- list.files(path, recursive = TRUE, full.names = TRUE)
  info <- file.info(files)
  keep <- !is.na(info$isdir) & !info$isdir & !is.na(info$size)
  sizes <- as.numeric(info$size[keep])
  names(sizes) <- normalizePath(files[keep], winslash = "/", mustWork = FALSE)
  sizes
}

nep_measure_jdbc_download <- function(
  downloader,
  dbms,
  path,
  report_metrics = identical(.Platform$OS.type, "windows"),
  capture_http = FALSE
) {
  before <- nep_jdbc_file_sizes(path)
  started <- proc.time()[["elapsed"]]
  outcome <- "failed"
  on.exit({
    elapsed_ms <- round((proc.time()[["elapsed"]] - started) * 1000)
    after <- nep_jdbc_file_sizes(path)
    changed <- names(after)[
      !names(after) %in% names(before) |
        after != before[match(names(after), names(before))]
    ]
    bytes_written <- sum(after[changed], na.rm = TRUE)
    throughput <- if (elapsed_ms > 0) round(bytes_written * 1000 / elapsed_ms) else 0
    if (report_metrics) {
      message(sprintf(
        paste0(
          "Download metrics stage=jdbc_driver dbms=%s outcome=%s ",
          "bytes_written=%s elapsed_ms=%s throughput_bytes_per_sec=%s"
        ),
        dbms, outcome, bytes_written, elapsed_ms, throughput
      ))
    }
  }, add = TRUE)

  if (capture_http) {
    suppressMessages(trace(
      "download.file",
      tracer = quote({
        .nep_jdbc_started <- proc.time()[["elapsed"]]
        .nep_jdbc_url <- as.character(url)[[1]]
        .nep_jdbc_destfile <- destfile
      }),
      exit = quote({
        .nep_jdbc_result <- returnValue()
        .nep_jdbc_elapsed_ms <- round(
          (proc.time()[["elapsed"]] - .nep_jdbc_started) * 1000
        )
        .nep_jdbc_bytes <- if (file.exists(.nep_jdbc_destfile)) {
          file.info(.nep_jdbc_destfile)$size
        } else {
          0
        }
        .nep_jdbc_outcome <- if (identical(as.integer(.nep_jdbc_result), 0L)) {
          "success"
        } else {
          "failed"
        }
        .nep_jdbc_throughput <- if (.nep_jdbc_elapsed_ms > 0) {
          round(.nep_jdbc_bytes * 1000 / .nep_jdbc_elapsed_ms)
        } else {
          0
        }
        .nep_jdbc_safe_url <- sub("[?#].*$", "", .nep_jdbc_url)
        .nep_jdbc_safe_url <- sub(
          "^(https?://)[^/@]*@", "\\1", .nep_jdbc_safe_url, perl = TRUE
        )
        if (grepl("^file://", .nep_jdbc_safe_url, ignore.case = TRUE)) {
          .nep_jdbc_safe_url <- "file://<local>"
        }
        message(sprintf(
          paste0(
            "Download metrics stage=jdbc_driver_http outcome=%s ",
            "download_file_result=%s bytes=%s elapsed_ms=%s ",
            "throughput_bytes_per_sec=%s url=%s"
          ),
          .nep_jdbc_outcome,
          paste(.nep_jdbc_result, collapse = ","),
          .nep_jdbc_bytes,
          .nep_jdbc_elapsed_ms,
          .nep_jdbc_throughput,
          .nep_jdbc_safe_url
        ))
      }),
      print = FALSE,
      where = asNamespace("utils")
    ))
    on.exit(
      suppressMessages(untrace("download.file", where = asNamespace("utils"))),
      add = TRUE
    )
  }

  result <- downloader(dbms, pathToDriver = path)
  outcome <- "success"
  result
}

nep_resolve_jdbc_driver <- function(
  path,
  dbms,
  auto_download,
  connector_version,
  downloader = DatabaseConnector::downloadJdbcDrivers
) {
  if (nep_has_jdbc_driver(path, dbms, connector_version)) {
    return(path)
  }
  if (auto_download) {
    if (!nzchar(path)) {
      path <- file.path(tempdir(), "nep-setup-test-jdbc")
    }
    if (!dir.exists(path) && !dir.create(path, recursive = TRUE)) {
      stop("Could not create JDBC driver directory: ", path, call. = FALSE)
    }
    download_dbms <- if (identical(dbms, "synapse")) "sql server" else dbms
    capture_http <- identical(.Platform$OS.type, "windows") &&
      identical(downloader, DatabaseConnector::downloadJdbcDrivers)
    nep_measure_jdbc_download(
      downloader, download_dbms, path, capture_http = capture_http
    )
  }
  if (!nep_has_jdbc_driver(path, dbms, connector_version)) {
    stop(
      "No matching JDBC driver JAR for ", dbms,
      " and DatabaseConnector ", connector_version,
      " found in the selected runtime or configured JDBC directory: ", path,
      call. = FALSE
    )
  }
  path
}
