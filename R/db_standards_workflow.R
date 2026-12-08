db_standard_file_history <- function(conn, checksum_sha256) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT batch_id, name, status, source_file_name, created_at",
      "FROM import_batches",
      "WHERE project_fk = 1 AND batch_type = 'standards' AND source_checksum_sha256 = ? AND deleted_at IS NULL",
      "ORDER BY created_at DESC"
    ),
    params = list(checksum_sha256)
  )
}

db_insert_standard_import_batch <- function(conn, values) {
  columns <- c(
    "batch_id", "project_fk", "batch_type", "name", "status", "import_mode", "source_file_name",
    "source_relative_path", "source_sheet_name", "source_checksum_sha256", "source_file_size_bytes",
    "source_row_count", "source_column_count", "detected_columns_json", "unknown_columns_json",
    "missing_columns_json", "created_at", "updated_at"
  )
  DBI::dbExecute(
    conn,
    paste0(
      "INSERT INTO import_batches(", paste(columns, collapse = ", "), ") VALUES (",
      paste(rep("?", length(columns)), collapse = ", "), ")"
    ),
    params = unname(values[columns])
  )
  DBI::dbGetQuery(conn, "SELECT id FROM import_batches WHERE batch_id = ?", params = list(values$batch_id))$id[[1L]]
}

db_insert_standard_import_row <- function(conn, batch_fk, row_number, row_values, raw_values_json,
                                          normalized_values_json, now) {
  fields <- standards_template_fields()
  import_row_id <- next_public_id(conn, "IMPORT_ROW")
  columns <- c("import_row_id", "import_batch_fk", "row_number", fields, "raw_values_json", "normalized_values_json", "created_at", "updated_at")
  values <- c(
    list(import_row_id, batch_fk, row_number),
    lapply(fields, function(field) db_text(row_values[[field]])),
    list(raw_values_json, normalized_values_json, now, now)
  )
  DBI::dbExecute(
    conn,
    paste0(
      "INSERT INTO standard_import_rows(", paste(columns, collapse = ", "), ") VALUES (",
      paste(rep("?", length(columns)), collapse = ", "), ")"
    ),
    params = values
  )
  list(
    id = DBI::dbGetQuery(conn, "SELECT id FROM standard_import_rows WHERE import_row_id = ?", params = list(import_row_id))$id[[1L]],
    import_row_id = import_row_id
  )
}

db_insert_input_provenance <- function(conn, batch_fk, import_row_fk, field_name, value, now) {
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO field_provenance(",
      "import_batch_fk, import_row_fk, entity_type, field_name, input_value, final_value, source, created_at, updated_at",
      ") VALUES (?, ?, 'import_row', ?, ?, ?, 'input', ?, ?)"
    ),
    params = list(batch_fk, import_row_fk, field_name, value, value, now, now)
  )
}

db_list_standard_import_batches <- function(conn, include_cancelled = TRUE) {
  cancelled_sql <- if (isTRUE(include_cancelled)) "" else "AND status <> 'cancelled'"
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT batch_id, name, status, import_mode, source_file_name, source_relative_path,",
      "source_row_count, source_column_count, source_checksum_sha256, validated_at, created_at, updated_at",
      "FROM import_batches WHERE project_fk = 1 AND batch_type = 'standards' AND deleted_at IS NULL",
      cancelled_sql,
      "ORDER BY created_at DESC"
    )
  )
}

db_get_standard_import_batch_record <- function(conn, batch_id) {
  DBI::dbGetQuery(
    conn,
    "SELECT * FROM import_batches WHERE project_fk = 1 AND batch_type = 'standards' AND batch_id = ? AND deleted_at IS NULL",
    params = list(batch_id)
  )
}

db_get_standard_import_rows <- function(conn, batch_fk) {
  DBI::dbGetQuery(
    conn,
    paste("SELECT * FROM standard_import_rows WHERE import_batch_fk = ? AND deleted_at IS NULL", "ORDER BY row_number"),
    params = list(batch_fk)
  )
}

db_get_standard_validation_issues <- function(conn, batch_fk) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT vi.*, sir.import_row_id, sir.row_number, sir.source_record_id, sir.name",
      "FROM validation_issues vi LEFT JOIN standard_import_rows sir ON sir.id = vi.import_row_fk",
      "WHERE vi.import_batch_fk = ? ORDER BY",
      "CASE vi.severity WHEN 'error' THEN 1 WHEN 'warning' THEN 2 ELSE 3 END, sir.row_number, vi.id"
    ),
    params = list(batch_fk)
  )
}

db_set_standard_batch_status <- function(conn, batch_fk, status, now = utc_now()) {
  DBI::dbExecute(
    conn,
    "UPDATE import_batches SET status = ?, updated_at = ? WHERE id = ?",
    params = list(status, now, batch_fk)
  )
}

db_find_existing_compound <- function(conn, compound_id) {
  DBI::dbGetQuery(
    conn,
    "SELECT id, compound_id FROM compounds WHERE project_fk = 1 AND compound_id = ? AND deleted_at IS NULL",
    params = list(compound_id)
  )
}

db_find_existing_standard <- function(conn, standard_id) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT s.id, s.standard_id, c.id AS compound_fk, c.compound_id",
      "FROM standards s JOIN compounds c ON c.id = s.compound_fk",
      "WHERE c.project_fk = 1 AND s.standard_id = ? AND s.deleted_at IS NULL AND c.deleted_at IS NULL"
    ),
    params = list(standard_id)
  )
}

db_clear_standard_validation_issues <- function(conn, batch_fk) {
  DBI::dbExecute(conn, "DELETE FROM validation_issues WHERE import_batch_fk = ?", params = list(batch_fk))
}

db_standard_import_row_fk <- function(conn, batch_fk, row_number) {
  DBI::dbGetQuery(
    conn,
    "SELECT id FROM standard_import_rows WHERE import_batch_fk = ? AND row_number = ?",
    params = list(batch_fk, row_number)
  )$id[[1L]]
}

db_insert_standard_validation_issue <- function(conn, batch_fk, row_fk, issue, now) {
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO validation_issues(",
      "import_batch_fk, import_row_fk, issue_code, issue_type, duplicate_group_id, field_name, field_value,",
      "severity, message, routed_to, action_status, created_at",
      ") VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    ),
    params = list(
      batch_fk, row_fk, issue$issue_code[[1L]], issue$issue_type[[1L]], db_text(issue$duplicate_group_id[[1L]]),
      db_text(issue$field_name[[1L]]), db_text(issue$field_value[[1L]]), issue$severity[[1L]], issue$message[[1L]],
      issue$routed_to[[1L]], issue$action_status[[1L]], now
    )
  )
}

db_update_standard_row_validation_statuses <- function(conn, batch_fk, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE standard_import_rows SET validation_status = CASE",
      "WHEN EXISTS (SELECT 1 FROM validation_issues vi WHERE vi.import_row_fk = standard_import_rows.id AND vi.severity = 'error') THEN 'error'",
      "WHEN EXISTS (SELECT 1 FROM validation_issues vi WHERE vi.import_row_fk = standard_import_rows.id AND vi.severity = 'warning') THEN 'warning'",
      "ELSE 'valid' END, updated_at = ?",
      "WHERE import_batch_fk = ? AND validation_disposition = 'included' AND deleted_at IS NULL"
    ),
    params = list(now, batch_fk)
  )
}

db_get_standard_import_row_record <- function(conn, batch_fk, import_row_id) {
  DBI::dbGetQuery(
    conn,
    "SELECT * FROM standard_import_rows WHERE import_batch_fk = ? AND import_row_id = ? AND deleted_at IS NULL",
    params = list(batch_fk, import_row_id)
  )
}

db_update_standard_import_field <- function(conn, import_row_fk, field_name, field_value, normalized_values_json, now) {
  if (!field_name %in% standards_template_fields()) stop("This field cannot be edited on the Validate page.", call. = FALSE)
  sql <- paste0("UPDATE standard_import_rows SET ", field_name, " = ?, normalized_values_json = ?, updated_at = ? WHERE id = ?")
  DBI::dbExecute(conn, sql, params = list(db_text(field_value), normalized_values_json, now, import_row_fk))
}

db_insert_manual_field_provenance <- function(conn, batch_fk, import_row_fk, field_name, old_value, new_value, now) {
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO field_provenance(",
      "import_batch_fk, import_row_fk, entity_type, field_name, input_value, final_value, source,",
      "source_identifier, selected_by, selected_at, created_at, updated_at",
      ") VALUES (?, ?, 'import_row', ?, ?, ?, 'manual', ?, 'user', ?, ?, ?)"
    ),
    params = list(batch_fk, import_row_fk, field_name, db_text(old_value), db_text(new_value), paste0("validate-edit:", now), now, now, now)
  )
}

db_set_standard_row_disposition <- function(conn, import_row_fk, disposition, note, now) {
  if (!disposition %in% c("included", "excluded")) stop("Invalid record disposition.", call. = FALSE)
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE standard_import_rows SET validation_disposition = ?, disposition_note = ?, disposition_at = ?,",
      "validation_status = 'pending',",
      "enrichment_status = CASE WHEN ? = 'excluded' THEN 'not_required' ELSE 'pending' END,",
      "classification_status = CASE WHEN ? = 'excluded' THEN 'not_required' ELSE 'pending' END,",
      "updated_at = ? WHERE id = ?"
    ),
    params = list(disposition, db_text(note), now, disposition, disposition, now, import_row_fk)
  )
}

db_reset_standard_batch_validation <- function(conn, batch_fk, now) {
  db_clear_standard_validation_issues(conn, batch_fk)
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE standard_import_rows SET validation_status = 'pending', updated_at = ?",
      "WHERE import_batch_fk = ? AND validation_disposition = 'included' AND deleted_at IS NULL"
    ),
    params = list(now, batch_fk)
  )
  DBI::dbExecute(
    conn,
    "UPDATE import_batches SET status = 'staged', validated_at = NULL, enriched_at = NULL, updated_at = ? WHERE id = ?",
    params = list(now, batch_fk)
  )
}

db_finish_standard_validation <- function(conn, batch_fk, now) {
  DBI::dbExecute(
    conn,
    "UPDATE import_batches SET status = 'staged', validated_at = ?, updated_at = ? WHERE id = ?",
    params = list(now, now, batch_fk)
  )
}
