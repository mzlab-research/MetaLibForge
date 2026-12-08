project_db_path <- function(project_root) {
  file.path(normalize_project_path(project_root), "project.sqlite")
}

db_connect_project <- function(project_root, read_only = FALSE) {
  db_path <- project_db_path(project_root)
  if (!file.exists(db_path)) {
    stop("Project database does not exist: ", db_path, call. = FALSE)
  }

  flags <- if (isTRUE(read_only)) RSQLite::SQLITE_RO else RSQLite::SQLITE_RWC
  conn <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path, flags = flags)
  tryCatch({
    DBI::dbExecute(conn, "PRAGMA foreign_keys = ON")
    DBI::dbExecute(conn, "PRAGMA busy_timeout = 5000")
    if (!isTRUE(read_only)) DBI::dbExecute(conn, "PRAGMA journal_mode = WAL")
  }, error = function(e) {
    DBI::dbDisconnect(conn)
    stop(e)
  })
  conn
}

with_project_db <- function(project_root, code, read_only = FALSE) {
  conn <- db_connect_project(project_root, read_only = read_only)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  force(code)
}

