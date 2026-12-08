db_get_api_cache_entry <- function(conn, provider, query_type, normalized_query) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT * FROM api_cache_entries",
      "WHERE provider = ? AND query_type = ? AND normalized_query = ?"
    ),
    params = list(provider, query_type, normalized_query)
  )
}

db_touch_api_cache_entry <- function(conn, cache_entry_fk, now) {
  DBI::dbExecute(
    conn,
    "UPDATE api_cache_entries SET last_accessed_at = ?, updated_at = ? WHERE id = ?",
    params = list(now, now, cache_entry_fk)
  )
}

db_upsert_api_cache_entry <- function(conn, values) {
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO api_cache_entries(",
      "provider, query_type, normalized_query, request_url, status_code, response_relative_path,",
      "response_checksum_sha256, response_content_type, retrieved_at, last_accessed_at, error_message, created_at, updated_at",
      ") VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      "ON CONFLICT(provider, query_type, normalized_query) DO UPDATE SET",
      "request_url = excluded.request_url, status_code = excluded.status_code,",
      "response_relative_path = excluded.response_relative_path, response_checksum_sha256 = excluded.response_checksum_sha256,",
      "response_content_type = excluded.response_content_type, retrieved_at = excluded.retrieved_at,",
      "last_accessed_at = excluded.last_accessed_at, error_message = excluded.error_message, updated_at = excluded.updated_at"
    ),
    params = unname(values[c(
      "provider", "query_type", "normalized_query", "request_url", "status_code", "response_relative_path",
      "response_checksum_sha256", "response_content_type", "retrieved_at", "last_accessed_at",
      "error_message", "created_at", "updated_at"
    )])
  )
  DBI::dbGetQuery(
    conn,
    "SELECT id FROM api_cache_entries WHERE provider = ? AND query_type = ? AND normalized_query = ?",
    params = list(values$provider, values$query_type, values$normalized_query)
  )$id[[1L]]
}

db_get_project_compound_candidate <- function(conn, compound_id = NULL, standard_id = NULL) {
  if (!is.null(standard_id) && nzchar(standard_id)) {
    return(DBI::dbGetQuery(
      conn,
      paste(
        "SELECT c.*, s.standard_id FROM standards s JOIN compounds c ON c.id = s.compound_fk",
        "WHERE c.project_fk = 1 AND s.standard_id = ? AND c.deleted_at IS NULL AND s.deleted_at IS NULL"
      ),
      params = list(standard_id)
    ))
  }
  DBI::dbGetQuery(
    conn,
    "SELECT c.*, NULL AS standard_id FROM compounds c WHERE c.project_fk = 1 AND c.compound_id = ? AND c.deleted_at IS NULL",
    params = list(compound_id)
  )
}

db_enrichment_blocking_error_count <- function(conn, batch_fk) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT COUNT(*) AS n FROM validation_issues vi",
      "LEFT JOIN standard_import_rows sir ON sir.id = vi.import_row_fk",
      "WHERE vi.import_batch_fk = ? AND vi.severity = 'error'",
      "AND (vi.import_row_fk IS NULL OR sir.validation_disposition = 'included')"
    ),
    params = list(batch_fk)
  )$n[[1L]]
}

db_rows_for_enrichment <- function(conn, batch_fk, retry = c("all", "failed", "classyfire")) {
  retry <- match.arg(retry)
  where <- switch(
    retry,
    all = "",
    failed = "AND (enrichment_status = 'failed' OR resolution_status = 'not_found')",
    classyfire = "AND resolution_status = 'resolved' AND classification_status IN ('pending', 'failed')"
  )
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT * FROM standard_import_rows",
      "WHERE import_batch_fk = ? AND validation_disposition = 'included' AND deleted_at IS NULL",
      where, "ORDER BY row_number"
    ),
    params = list(batch_fk)
  )
}

db_prepare_enrichment_batch <- function(conn, batch_fk, row_fks, now) {
  if (!length(row_fks)) return(invisible(0L))
  placeholders <- paste(rep("?", length(row_fks)), collapse = ",")
  DBI::dbExecute(
    conn,
    paste0(
      "UPDATE standard_import_rows SET enrichment_status = 'running', enrichment_message = NULL, updated_at = ? ",
      "WHERE id IN (", placeholders, ")"
    ),
    params = c(list(now), as.list(row_fks))
  )
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE import_batches SET status = 'enriching',",
      "enrichment_started_at = COALESCE(enrichment_started_at, ?), updated_at = ? WHERE id = ?"
    ),
    params = list(now, now, batch_fk)
  )
}

db_start_enrichment_progress <- function(conn, batch_fk, task_type, total_rows, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE import_batches SET enrichment_progress_status = 'running', enrichment_task_type = ?,",
      "enrichment_total_rows = ?, enrichment_completed_rows = 0,",
      "enrichment_current_import_row_id = NULL, enrichment_current_name = NULL,",
      "enrichment_progress_message = ?, enrichment_heartbeat_at = ?, updated_at = ? WHERE id = ?"
    ),
    params = list(
      task_type, as.integer(total_rows),
      if (task_type == "classyfire") "Preparing ClassyFire classification retry." else "Preparing metabolite identity lookup.",
      now, now, batch_fk
    )
  )
}

db_update_enrichment_progress <- function(conn, batch_fk, completed_rows, import_row_id = NULL,
                                          current_name = NULL, message = NULL, now = utc_now()) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE import_batches SET enrichment_completed_rows = ?,",
      "enrichment_current_import_row_id = ?, enrichment_current_name = ?,",
      "enrichment_progress_message = ?, enrichment_heartbeat_at = ?, updated_at = ? WHERE id = ?"
    ),
    params = list(
      as.integer(completed_rows), db_text(import_row_id), db_text(current_name), db_text(message),
      now, now, batch_fk
    )
  )
}

db_finish_enrichment_progress <- function(conn, batch_fk, status = c("complete", "failed"),
                                          message = NULL, now = utc_now()) {
  status <- match.arg(status)
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE import_batches SET enrichment_progress_status = ?,",
      "enrichment_completed_rows = CASE WHEN ? = 'complete' THEN enrichment_total_rows ELSE enrichment_completed_rows END,",
      "enrichment_current_import_row_id = NULL, enrichment_current_name = NULL,",
      "enrichment_progress_message = ?, enrichment_heartbeat_at = ?, updated_at = ? WHERE id = ?"
    ),
    params = list(status, status, db_text(message), now, now, batch_fk)
  )
}

db_get_enrichment_progress <- function(conn, batch_fk) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT batch_id, enrichment_progress_status, enrichment_task_type, enrichment_total_rows,",
      "enrichment_completed_rows, enrichment_current_import_row_id, enrichment_current_name,",
      "enrichment_progress_message, enrichment_heartbeat_at, enrichment_started_at, enriched_at",
      "FROM import_batches WHERE id = ?"
    ),
    params = list(batch_fk)
  )
}

db_clear_row_enrichment <- function(conn, import_row_fk) {
  DBI::dbExecute(
    conn,
    "UPDATE standard_import_rows SET selected_candidate_fk = NULL WHERE id = ?",
    params = list(import_row_fk)
  )
  DBI::dbExecute(conn, "DELETE FROM compound_candidates WHERE import_row_fk = ?", params = list(import_row_fk))
  DBI::dbExecute(
    conn,
    paste(
      "DELETE FROM field_provenance WHERE import_row_fk = ?",
      "AND source IN ('project', 'pubchem', 'cir', 'classyfire', 'system')"
    ),
    params = list(import_row_fk)
  )
}

db_invalidate_row_enrichment <- function(conn, import_row_fk, now) {
  db_clear_row_enrichment(conn, import_row_fk)
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE standard_import_rows SET enrichment_status = 'pending', resolution_status = 'pending',",
      "enrichment_query_type = NULL, enrichment_query_value = NULL, enrichment_provider = NULL,",
      "enrichment_message = NULL, classification_status = 'pending', identity_confidence = NULL,",
      "enriched_at = NULL, updated_at = ? WHERE id = ?"
    ),
    params = list(now, import_row_fk)
  )
}

db_insert_compound_candidate <- function(conn, import_row_fk, candidate, now) {
  candidate_id <- next_public_id(conn, "CANDIDATE")
  columns <- c(
    "candidate_id", "import_row_fk", "provider", "source_identifier", "preferred_name", "synonym",
    "cas_id", "pubchem_cid", "inchikey", "canonical_smiles", "isomeric_smiles", "inchi",
    "molecular_formula", "monoisotopic_mass", "molecular_weight", "hmdb_id", "kegg_id", "chebi_id",
    "lipidmaps_id", "kingdom", "superclass", "class", "subclass", "direct_parent",
    "match_evidence_json", "confidence", "selected", "cache_entry_fk", "synonyms_json",
    "alternative_parents_json", "classification_status", "classification_error",
    "classyfire_cache_entry_fk", "created_at", "updated_at"
  )
  values <- c(
    list(candidate_id, import_row_fk),
    lapply(candidate[c(
      "provider", "source_identifier", "preferred_name", "synonym", "cas_id", "pubchem_cid", "inchikey",
      "canonical_smiles", "isomeric_smiles", "inchi", "molecular_formula", "monoisotopic_mass",
      "molecular_weight", "hmdb_id", "kegg_id", "chebi_id", "lipidmaps_id", "kingdom", "superclass",
      "class", "subclass", "direct_parent", "match_evidence_json", "confidence"
    )], function(x) if (is.null(x) || !length(x)) NA else x[[1L]]),
    list(0L),
    lapply(candidate[c(
      "cache_entry_fk", "synonyms_json", "alternative_parents_json", "classification_status",
      "classification_error", "classyfire_cache_entry_fk"
    )], function(x) if (is.null(x) || !length(x)) NA else x[[1L]]),
    list(now, now)
  )
  DBI::dbExecute(
    conn,
    paste0(
      "INSERT INTO compound_candidates(", paste(columns, collapse = ", "), ") VALUES (",
      paste(rep("?", length(columns)), collapse = ", "), ")"
    ),
    params = unname(values)
  )
  row <- DBI::dbGetQuery(conn, "SELECT id FROM compound_candidates WHERE candidate_id = ?", params = list(candidate_id))
  list(id = row$id[[1L]], candidate_id = candidate_id)
}

db_select_compound_candidate <- function(conn, import_row_fk, candidate_fk, now) {
  DBI::dbExecute(conn, "UPDATE compound_candidates SET selected = 0, updated_at = ? WHERE import_row_fk = ?", params = list(now, import_row_fk))
  DBI::dbExecute(conn, "UPDATE compound_candidates SET selected = 1, updated_at = ? WHERE id = ? AND import_row_fk = ?", params = list(now, candidate_fk, import_row_fk))
}

db_insert_suggested_provenance <- function(conn, batch_fk, import_row_fk, candidate, row, now) {
  fields <- c(
    "preferred_name", "cas_id", "pubchem_cid", "inchikey", "canonical_smiles", "isomeric_smiles",
    "inchi", "molecular_formula", "monoisotopic_mass", "molecular_weight", "hmdb_id", "kegg_id",
    "chebi_id", "lipidmaps_id", "kingdom", "superclass", "class", "subclass", "direct_parent"
  )
  input_map <- c(
    preferred_name = "name", cas_id = "cas_id", pubchem_cid = "pubchem_cid", inchikey = "inchikey",
    canonical_smiles = "smiles", molecular_formula = "molecular_formula", hmdb_id = "hmdb_id",
    kegg_id = "kegg_id", chebi_id = "chebi_id", lipidmaps_id = "lipidmaps_id", class = "class"
  )
  for (field in fields) {
    value <- candidate[[field]]
    if (is.null(value) || !length(value) || is.na(value[[1L]]) || !nzchar(as.character(value[[1L]]))) next
    source <- if (field %in% c("kingdom", "superclass", "class", "subclass", "direct_parent") && identical(candidate$classification_status, "complete")) "classyfire" else candidate$provider
    source_id <- if (identical(source, "classyfire")) candidate$inchikey else candidate$source_identifier
    input_field <- unname(input_map[field])
    input_value <- if (length(input_field) && input_field %in% names(row)) row[[input_field]][[1L]] else NA_character_
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO field_provenance(",
        "import_batch_fk, import_row_fk, entity_type, field_name, input_value, suggested_value, source,",
        "source_identifier, retrieved_at, confidence, created_at, updated_at",
        ") VALUES (?, ?, 'compound', ?, ?, ?, ?, ?, ?, ?, ?, ?)",
        "ON CONFLICT(import_row_fk, entity_type, field_name, source, source_identifier) DO UPDATE SET",
        "suggested_value = excluded.suggested_value, retrieved_at = excluded.retrieved_at,",
        "confidence = excluded.confidence, updated_at = excluded.updated_at"
      ),
      params = list(
        batch_fk, import_row_fk, field, db_text(input_value), as.character(value[[1L]]), source,
        db_text(source_id), now, candidate$confidence, now, now
      )
    )
  }
}

db_finish_enrichment_row <- function(conn, import_row_fk, values, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE standard_import_rows SET enrichment_status = ?, resolution_status = ?,",
      "enrichment_query_type = ?, enrichment_query_value = ?, enrichment_provider = ?,",
      "enrichment_message = ?, classification_status = ?, selected_candidate_fk = ?,",
      "identity_confidence = ?, enriched_at = ?, updated_at = ? WHERE id = ?"
    ),
    params = list(
      values$enrichment_status, values$resolution_status, db_text(values$query_type),
      db_text(values$query_value), db_text(values$provider), db_text(values$message),
      values$classification_status, values$selected_candidate_fk %||% NA_integer_,
      values$identity_confidence %||% NA_real_, now, now, import_row_fk
    )
  )
}

db_finish_enrichment_batch <- function(conn, batch_fk, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE import_batches SET status = 'review', enriched_at = ?, updated_at = ?",
      "WHERE id = ?"
    ),
    params = list(now, now, batch_fk)
  )
}

db_enrichment_overview <- function(conn, batch_fk) {
  rows <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT sir.id, sir.import_row_id, sir.row_number, sir.source_record_id, sir.name,",
      "sir.validation_disposition, sir.enrichment_query_type, sir.enrichment_query_value, sir.enrichment_provider,",
      "sir.enrichment_status, sir.resolution_status, sir.enrichment_message, sir.classification_status,",
      "sir.identity_confidence, cc.candidate_id, cc.preferred_name AS resolved_name, cc.pubchem_cid,",
      "cc.inchikey, cc.molecular_formula, cc.class, cc.confidence,",
      "(SELECT COUNT(*) FROM compound_candidates all_cc WHERE all_cc.import_row_fk = sir.id) AS candidate_count",
      "FROM standard_import_rows sir LEFT JOIN compound_candidates cc ON cc.id = sir.selected_candidate_fk",
      "WHERE sir.import_batch_fk = ? AND sir.deleted_at IS NULL ORDER BY sir.row_number"
    ),
    params = list(batch_fk)
  )
  candidates <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT cc.*, sir.import_row_id, sir.row_number, sir.name AS input_name",
      "FROM compound_candidates cc JOIN standard_import_rows sir ON sir.id = cc.import_row_fk",
      "WHERE sir.import_batch_fk = ? ORDER BY sir.row_number, cc.confidence DESC, cc.id"
    ),
    params = list(batch_fk)
  )
  provenance <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT fp.*, sir.import_row_id FROM field_provenance fp",
      "JOIN standard_import_rows sir ON sir.id = fp.import_row_fk",
      "WHERE fp.import_batch_fk = ? AND fp.entity_type = 'compound'",
      "ORDER BY sir.row_number, fp.field_name, fp.id"
    ),
    params = list(batch_fk)
  )
  list(rows = rows, candidates = candidates, provenance = provenance)
}

db_update_candidate_classification <- function(conn, candidate_fk, result, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE compound_candidates SET kingdom = ?, superclass = ?, class = ?, subclass = ?, direct_parent = ?,",
      "alternative_parents_json = ?, classification_status = ?, classification_error = ?,",
      "classyfire_cache_entry_fk = ?, updated_at = ? WHERE id = ?"
    ),
    params = list(
      db_text(result$kingdom), db_text(result$superclass), db_text(result$class), db_text(result$subclass),
      db_text(result$direct_parent), result$alternative_parents_json %||% "[]", result$status,
      db_text(result$error), result$cache_entry_id %||% NA_integer_, now, candidate_fk
    )
  )
}
