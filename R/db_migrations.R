migration_directory <- function() {
  root <- getOption("mlb.app_root", normalizePath(getwd(), winslash = "/", mustWork = TRUE))
  file.path(root, "inst", "schema")
}

split_migration_sql <- function(sql_text) {
  chunks <- strsplit(sql_text, "(?m)^-- statement-break[[:space:]]*$", perl = TRUE)[[1L]]
  chunks <- trimws(chunks)
  chunks[nzchar(chunks)]
}

available_migrations <- function(schema_dir = migration_directory()) {
  files <- list.files(schema_dir, pattern = "^[0-9]{3}_.+\\.sql$", full.names = TRUE)
  if (!length(files)) stop("No database migration found.", call. = FALSE)
  versions <- as.integer(sub("^([0-9]{3}).*$", "\\1", basename(files)))
  if (anyDuplicated(versions)) stop("Duplicate migration version.", call. = FALSE)
  data.frame(version = versions, path = files, name = basename(files), stringsAsFactors = FALSE)[order(versions), ]
}

applied_migration_versions <- function(conn) {
  if (!DBI::dbExistsTable(conn, "schema_migrations")) return(integer())
  DBI::dbGetQuery(conn, "SELECT version FROM schema_migrations ORDER BY version")$version
}

apply_migrations <- function(conn, schema_dir = migration_directory()) {
  migrations <- available_migrations(schema_dir)
  applied <- applied_migration_versions(conn)
  pending <- migrations[!migrations$version %in% applied, , drop = FALSE]
  if (!nrow(pending)) return(invisible(applied))

  for (i in seq_len(nrow(pending))) {
    migration <- pending[i, ]
    sql_text <- paste(readLines(migration$path, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    statements <- split_migration_sql(sql_text)
    DBI::dbWithTransaction(conn, {
      for (statement in statements) DBI::dbExecute(conn, statement)
      DBI::dbExecute(
        conn,
        "INSERT INTO schema_migrations(version, name, applied_at) VALUES (?, ?, ?)",
        params = list(migration$version, migration$name, utc_now())
      )
    })
  }
  invisible(applied_migration_versions(conn))
}

initialize_database <- function(db_path, schema_dir = migration_directory()) {
  parent <- dirname(db_path)
  if (!dir.exists(parent)) dir.create(parent, recursive = TRUE)
  conn <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbExecute(conn, "PRAGMA foreign_keys = ON")
  DBI::dbExecute(conn, "PRAGMA busy_timeout = 5000")
  DBI::dbExecute(conn, "PRAGMA journal_mode = WAL")
  apply_migrations(conn, schema_dir = schema_dir)
  invisible(db_path)
}

