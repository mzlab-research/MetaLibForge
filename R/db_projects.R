db_get_project <- function(conn) {
  result <- DBI::dbGetQuery(conn, "SELECT * FROM projects WHERE id = 1 AND deleted_at IS NULL")
  if (nrow(result) != 1L) stop("The project database has no valid project record.", call. = FALSE)
  result[1L, , drop = FALSE]
}

db_get_active_method <- function(conn) {
  result <- DBI::dbGetQuery(conn, "SELECT * FROM method_configs WHERE project_fk = 1 AND status = 'active'")
  if (nrow(result) != 1L) stop("A project must have exactly one active method.", call. = FALSE)
  result[1L, , drop = FALSE]
}

db_get_acquisition_modes <- function(conn, method_config_fk) {
  DBI::dbGetQuery(
    conn,
    "SELECT ion_mode FROM acquisition_modes WHERE method_config_fk = ? ORDER BY CASE ion_mode WHEN 'positive' THEN 1 ELSE 2 END",
    params = list(method_config_fk)
  )$ion_mode
}

db_get_gradient <- function(conn, method_config_fk, ion_mode = NULL) {
  if (is.null(ion_mode) || !nzchar(as.character(ion_mode)[[1L]])) {
    modes <- db_get_acquisition_modes(conn, method_config_fk)
    ion_mode <- if (length(modes)) modes[[1L]] else "positive"
  }
  result <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT time_min, mobile_phase_a_percent, mobile_phase_b_percent, flow_rate_ml_min",
      "FROM lc_gradient_steps WHERE method_config_fk = ? AND ion_mode = ? ORDER BY step_order"
    ),
    params = list(method_config_fk, ion_mode)
  )
  if (!nrow(result)) empty_gradient() else result
}

db_get_gradients <- function(conn, method_config_fk) {
  modes <- db_get_acquisition_modes(conn, method_config_fk)
  stats::setNames(lapply(modes, function(mode) db_get_gradient(conn, method_config_fk, mode)), modes)
}

db_get_lc_methods <- function(conn, method_config_fk) {
  if (!DBI::dbExistsTable(conn, "lc_methods")) return(list())
  result <- DBI::dbGetQuery(
    conn,
    "SELECT * FROM lc_methods WHERE method_config_fk = ? ORDER BY ion_mode",
    params = list(method_config_fk)
  )
  if (!nrow(result)) return(list())
  split(result, result$ion_mode)
}

db_get_ms_methods <- function(conn, method_config_fk) {
  result <- DBI::dbGetQuery(
    conn,
    "SELECT * FROM ms_methods WHERE method_config_fk = ? ORDER BY ion_mode",
    params = list(method_config_fk)
  )
  split(result, result$ion_mode)
}

db_project_counts <- function(conn) {
  queries <- c(
    compounds = "SELECT COUNT(*) FROM compounds WHERE deleted_at IS NULL",
    standards = "SELECT COUNT(*) FROM standards WHERE deleted_at IS NULL",
    solutions = "SELECT COUNT(*) FROM standard_solutions WHERE deleted_at IS NULL",
    ion_targets = "SELECT COUNT(*) FROM ion_targets WHERE deleted_at IS NULL",
    raw_files = "SELECT COUNT(*) FROM raw_files WHERE deleted_at IS NULL",
    ms2_spectra = "SELECT COUNT(*) FROM library_spectra",
    library_entries = "SELECT COUNT(*) FROM library_entries WHERE status = 'active' AND deleted_at IS NULL",
    library_compounds = "SELECT COUNT(DISTINCT compound_fk) FROM library_entries WHERE status = 'active' AND deleted_at IS NULL",
    compounds_without_library_spectra = "SELECT COUNT(*) FROM compounds c WHERE c.deleted_at IS NULL AND c.review_status = 'approved' AND NOT EXISTS (SELECT 1 FROM library_entries le WHERE le.compound_fk = c.id AND le.status = 'active' AND le.deleted_at IS NULL)"
  )
  values <- vapply(queries, function(sql) DBI::dbGetQuery(conn, sql)[[1L]], numeric(1L))
  as.list(values)
}

db_insert_audit <- function(conn, event_type, entity_type, entity_public_id = NULL, details = list(), actor = "system") {
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO audit_events(project_fk, event_type, entity_type, entity_public_id, actor, details_json, created_at)",
      "VALUES (1, ?, ?, ?, ?, ?, ?)"
    ),
    params = list(
      event_type,
      entity_type,
      db_text(entity_public_id),
      actor,
      jsonlite::toJSON(details, auto_unbox = TRUE, null = "null"),
      utc_now()
    )
  )
}
