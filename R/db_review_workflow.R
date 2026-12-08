db_get_review_batch <- function(conn, batch_id) {
  DBI::dbGetQuery(
    conn,
    "SELECT * FROM import_batches WHERE project_fk = 1 AND batch_type = 'standards' AND batch_id = ? AND deleted_at IS NULL",
    params = list(batch_id)
  )
}

db_get_review_row <- function(conn, batch_fk, import_row_id) {
  DBI::dbGetQuery(
    conn,
    "SELECT * FROM standard_import_rows WHERE import_batch_fk = ? AND import_row_id = ? AND deleted_at IS NULL",
    params = list(batch_fk, import_row_id)
  )
}

db_get_review_candidate <- function(conn, import_row_fk, candidate_id) {
  DBI::dbGetQuery(
    conn,
    "SELECT * FROM compound_candidates WHERE import_row_fk = ? AND candidate_id = ?",
    params = list(import_row_fk, candidate_id)
  )
}

db_get_review_candidates <- function(conn, import_row_fk) {
  DBI::dbGetQuery(
    conn,
    "SELECT * FROM compound_candidates WHERE import_row_fk = ? ORDER BY selected DESC, confidence DESC, id",
    params = list(import_row_fk)
  )
}

db_mark_candidate_selected <- function(conn, import_row_fk, candidate_fk, reviewer, note, now) {
  DBI::dbExecute(
    conn,
    "UPDATE compound_candidates SET selected = 0, selected_by = NULL, selected_at = NULL, selection_note = NULL, updated_at = ? WHERE import_row_fk = ?",
    params = list(now, import_row_fk)
  )
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE compound_candidates SET selected = 1, selected_by = ?, selected_at = ?,",
      "selection_note = ?, updated_at = ? WHERE id = ? AND import_row_fk = ?"
    ),
    params = list(reviewer, now, db_text(note), now, candidate_fk, import_row_fk)
  )
}

db_update_row_selected_candidate <- function(conn, import_row_fk, candidate, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE standard_import_rows SET selected_candidate_fk = ?, resolution_status = 'resolved',",
      "identity_confidence = ?, classification_status = ?, review_status = 'needs_review', final_action = NULL,",
      "matched_compound_fk = NULL, matched_standard_fk = NULL, duplicate_confidence = NULL,",
      "reviewed_by = NULL, reviewed_at = NULL, updated_at = ? WHERE id = ?"
    ),
    params = list(candidate$id[[1L]], candidate$confidence[[1L]], candidate$classification_status[[1L]], now, import_row_fk)
  )
}

db_reset_row_review_decision <- function(conn, import_row_fk, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE standard_import_rows SET review_status = 'needs_review', final_action = NULL,",
      "matched_compound_fk = NULL, matched_standard_fk = NULL, duplicate_confidence = NULL,",
      "reviewed_by = NULL, reviewed_at = NULL, updated_at = ? WHERE id = ?"
    ),
    params = list(now, import_row_fk)
  )
}

db_get_review_field_values <- function(conn, import_row_fk) {
  DBI::dbGetQuery(
    conn,
    "SELECT * FROM review_field_values WHERE import_row_fk = ? ORDER BY field_name",
    params = list(import_row_fk)
  )
}

db_get_review_field_value <- function(conn, import_row_fk, field_name) {
  DBI::dbGetQuery(
    conn,
    "SELECT * FROM review_field_values WHERE import_row_fk = ? AND field_name = ?",
    params = list(import_row_fk, field_name)
  )
}

db_upsert_review_field_value <- function(conn, import_row_fk, field_name, final_value, source,
                                         source_identifier, provenance_fk, reviewer, now,
                                         overwrite_sources = NULL) {
  existing <- db_get_review_field_value(conn, import_row_fk, field_name)
  if (nrow(existing) && !is.null(overwrite_sources) && !existing$source[[1L]] %in% overwrite_sources) {
    return(invisible(existing$id[[1L]]))
  }
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO review_field_values(",
      "import_row_fk, field_name, final_value, source, source_identifier, provenance_fk,",
      "reviewed_by, reviewed_at, created_at, updated_at",
      ") VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      "ON CONFLICT(import_row_fk, field_name) DO UPDATE SET",
      "final_value = excluded.final_value, source = excluded.source, source_identifier = excluded.source_identifier,",
      "provenance_fk = excluded.provenance_fk, reviewed_by = excluded.reviewed_by,",
      "reviewed_at = excluded.reviewed_at, updated_at = excluded.updated_at"
    ),
    params = list(
      import_row_fk, field_name, db_text(final_value), source, db_text(source_identifier),
      provenance_fk %||% NA_integer_, reviewer, now, now, now
    )
  )
  invisible(TRUE)
}

db_mark_provenance_selected <- function(conn, provenance_fk, final_value, reviewer, now) {
  if (is.null(provenance_fk) || !length(provenance_fk) || is.na(provenance_fk)) return(invisible(FALSE))
  DBI::dbExecute(
    conn,
    "UPDATE field_provenance SET final_value = ?, selected_by = ?, selected_at = ?, updated_at = ? WHERE id = ?",
    params = list(db_text(final_value), reviewer, now, now, provenance_fk)
  )
  invisible(TRUE)
}

db_insert_review_manual_provenance <- function(conn, batch_fk, import_row_fk, field_name,
                                               input_value, final_value, reviewer, now) {
  source_identifier <- paste0(
    "review-edit:", now, ":", field_name, ":",
    substr(digest::digest(paste(runif(1L), Sys.getpid()), algo = "sha256"), 1L, 8L)
  )
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO field_provenance(",
      "import_batch_fk, import_row_fk, entity_type, field_name, input_value, final_value, source,",
      "source_identifier, selected_by, selected_at, created_at, updated_at",
      ") VALUES (?, ?, 'compound', ?, ?, ?, 'manual', ?, ?, ?, ?, ?)"
    ),
    params = list(
      batch_fk, import_row_fk, field_name, db_text(input_value), db_text(final_value),
      source_identifier, reviewer, now, now, now
    )
  )
  list(id = DBI::dbGetQuery(conn, "SELECT last_insert_rowid() AS id")$id[[1L]], source_identifier = source_identifier)
}

db_upsert_review_source_provenance <- function(conn, batch_fk, import_row_fk, field_name,
                                               input_value, suggested_value, existing_value,
                                               final_value, source, source_identifier,
                                               confidence, reviewer, now) {
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO field_provenance(",
      "import_batch_fk, import_row_fk, entity_type, field_name, input_value, suggested_value, existing_value,",
      "final_value, source, source_identifier, confidence, selected_by, selected_at, created_at, updated_at",
      ") VALUES (?, ?, 'compound', ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      "ON CONFLICT(import_row_fk, entity_type, field_name, source, source_identifier) DO UPDATE SET",
      "input_value = excluded.input_value, suggested_value = excluded.suggested_value,",
      "existing_value = excluded.existing_value, final_value = excluded.final_value,",
      "confidence = excluded.confidence, selected_by = excluded.selected_by,",
      "selected_at = excluded.selected_at, updated_at = excluded.updated_at"
    ),
    params = list(
      batch_fk, import_row_fk, field_name, db_text(input_value), db_text(suggested_value),
      db_text(existing_value), db_text(final_value), source, db_text(source_identifier),
      confidence %||% NA_real_, reviewer, now, now, now
    )
  )
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT id FROM field_provenance WHERE import_row_fk = ? AND entity_type = 'compound'",
      "AND field_name = ? AND source = ? AND COALESCE(source_identifier, '') = COALESCE(?, '')"
    ),
    params = list(import_row_fk, field_name, source, db_text(source_identifier))
  )$id[[1L]]
}

db_clear_duplicate_matches <- function(conn, import_row_fk) {
  DBI::dbExecute(conn, "DELETE FROM duplicate_matches WHERE import_row_fk = ?", params = list(import_row_fk))
}

db_get_duplicate_decision_snapshot <- function(conn, import_row_fk) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT DISTINCT matched_entity_type, matched_entity_public_id, decision, decision_note, decided_by, decided_at",
      "FROM duplicate_matches WHERE import_row_fk = ? AND decision IS NOT NULL"
    ),
    params = list(import_row_fk)
  )
}

db_restore_duplicate_decisions <- function(conn, import_row_fk, decisions, now) {
  if (is.null(decisions) || !nrow(decisions)) return(invisible(0L))
  restored <- 0L
  for (i in seq_len(nrow(decisions))) {
    restored <- restored + DBI::dbExecute(
      conn,
      paste(
        "UPDATE duplicate_matches SET decision = ?, decision_note = ?, decided_by = ?, decided_at = ?, updated_at = ?",
        "WHERE import_row_fk = ? AND matched_entity_type = ? AND matched_entity_public_id = ?"
      ),
      params = list(
        decisions$decision[[i]], db_text(decisions$decision_note[[i]]),
        db_text(decisions$decided_by[[i]]), db_text(decisions$decided_at[[i]]), now,
        import_row_fk, decisions$matched_entity_type[[i]], decisions$matched_entity_public_id[[i]]
      )
    )
  }
  invisible(restored)
}

db_upsert_duplicate_match <- function(conn, import_row_fk, entity_type, public_id, match_type,
                                      score, evidence_json, now) {
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO duplicate_matches(",
      "import_row_fk, matched_entity_type, matched_entity_public_id, match_type, score, evidence_json, created_at, updated_at",
      ") VALUES (?, ?, ?, ?, ?, ?, ?, ?)",
      "ON CONFLICT(import_row_fk, matched_entity_type, matched_entity_public_id, match_type) DO UPDATE SET",
      "score = excluded.score, evidence_json = excluded.evidence_json, updated_at = excluded.updated_at"
    ),
    params = list(import_row_fk, entity_type, public_id, match_type, score, evidence_json, now, now)
  )
}

db_get_duplicate_matches <- function(conn, import_row_fk) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT dm.*,",
      "CASE WHEN dm.matched_entity_type = 'compound' THEN c.preferred_name ELSE s.purchase_name END AS matched_name,",
      "CASE WHEN dm.matched_entity_type = 'standard' THEN c2.compound_id ELSE c.compound_id END AS compound_id,",
      "CASE WHEN dm.matched_entity_type = 'standard' THEN s.supplier ELSE NULL END AS supplier,",
      "CASE WHEN dm.matched_entity_type = 'standard' THEN s.catalog_number ELSE NULL END AS catalog_number,",
      "CASE WHEN dm.matched_entity_type = 'standard' THEN s.lot_number ELSE NULL END AS lot_number",
      "FROM duplicate_matches dm",
      "LEFT JOIN compounds c ON dm.matched_entity_type = 'compound' AND c.compound_id = dm.matched_entity_public_id",
      "LEFT JOIN standards s ON dm.matched_entity_type = 'standard' AND s.standard_id = dm.matched_entity_public_id",
      "LEFT JOIN compounds c2 ON s.compound_fk = c2.id",
      "WHERE dm.import_row_fk = ? ORDER BY dm.matched_entity_type, dm.score DESC, dm.id"
    ),
    params = list(import_row_fk)
  )
}

db_set_duplicate_decision <- function(conn, import_row_fk, entity_type, public_id, decision,
                                      note, reviewer, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE duplicate_matches SET decision = NULL, decision_note = NULL, decided_by = NULL, decided_at = NULL, updated_at = ?",
      "WHERE import_row_fk = ?"
    ),
    params = list(now, import_row_fk)
  )
  changed <- DBI::dbExecute(
    conn,
    paste(
      "UPDATE duplicate_matches SET decision = ?, decision_note = ?, decided_by = ?, decided_at = ?, updated_at = ?",
      "WHERE import_row_fk = ? AND matched_entity_type = ? AND matched_entity_public_id = ?"
    ),
    params = list(decision, db_text(note), reviewer, now, now, import_row_fk, entity_type, public_id)
  )
  if (changed < 1L) stop("Cannot find the specified duplicate-match record.", call. = FALSE)
}

db_clear_duplicate_decisions <- function(conn, import_row_fk, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE duplicate_matches SET decision = NULL, decision_note = NULL,",
      "decided_by = NULL, decided_at = NULL, updated_at = ? WHERE import_row_fk = ?"
    ),
    params = list(now, import_row_fk)
  )
}

db_apply_duplicate_target <- function(conn, import_row_fk, entity_type, public_id, now) {
  if (entity_type == "compound") {
    record <- DBI::dbGetQuery(
      conn,
      "SELECT id FROM compounds WHERE project_fk = 1 AND compound_id = ? AND deleted_at IS NULL",
      params = list(public_id)
    )
    if (nrow(record) != 1L) stop("The matched Compound no longer exists.", call. = FALSE)
    DBI::dbExecute(
      conn,
      "UPDATE standard_import_rows SET matched_compound_fk = ?, matched_standard_fk = NULL, duplicate_confidence = (SELECT MAX(score) FROM duplicate_matches WHERE import_row_fk = ? AND matched_entity_type = 'compound' AND matched_entity_public_id = ?), updated_at = ? WHERE id = ?",
      params = list(record$id[[1L]], import_row_fk, public_id, now, import_row_fk)
    )
  } else {
    record <- DBI::dbGetQuery(
      conn,
      paste(
        "SELECT s.id, s.compound_fk FROM standards s JOIN compounds c ON c.id = s.compound_fk",
        "WHERE c.project_fk = 1 AND s.standard_id = ? AND s.deleted_at IS NULL AND c.deleted_at IS NULL"
      ),
      params = list(public_id)
    )
    if (nrow(record) != 1L) stop("The matched Standard no longer exists.", call. = FALSE)
    DBI::dbExecute(
      conn,
      "UPDATE standard_import_rows SET matched_compound_fk = ?, matched_standard_fk = ?, duplicate_confidence = (SELECT MAX(score) FROM duplicate_matches WHERE import_row_fk = ? AND matched_entity_type = 'standard' AND matched_entity_public_id = ?), updated_at = ? WHERE id = ?",
      params = list(record$compound_fk[[1L]], record$id[[1L]], import_row_fk, public_id, now, import_row_fk)
    )
  }
}

db_set_review_decision <- function(conn, import_row_fk, final_action, review_status,
                                   note, reviewer, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE standard_import_rows SET final_action = ?, review_status = ?, review_note = ?,",
      "reviewed_by = ?, reviewed_at = ?, updated_at = ? WHERE id = ?"
    ),
    params = list(db_text(final_action), review_status, db_text(note), reviewer, now, now, import_row_fk)
  )
}

db_clear_duplicate_target <- function(conn, import_row_fk, now) {
  DBI::dbExecute(
    conn,
    "UPDATE standard_import_rows SET matched_compound_fk = NULL, matched_standard_fk = NULL, duplicate_confidence = NULL, updated_at = ? WHERE id = ?",
    params = list(now, import_row_fk)
  )
}

db_refresh_duplicate_target_state <- function(conn, import_row_fk, now) {
  target <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT sir.matched_compound_fk, sir.matched_standard_fk,",
      "c.compound_id AS matched_compound_id, s.standard_id AS matched_standard_id",
      "FROM standard_import_rows sir",
      "LEFT JOIN compounds c ON c.id = sir.matched_compound_fk AND c.deleted_at IS NULL",
      "LEFT JOIN standards s ON s.id = sir.matched_standard_fk AND s.deleted_at IS NULL",
      "WHERE sir.id = ?"
    ),
    params = list(import_row_fk)
  )
  if (nrow(target) != 1L) return(invisible(FALSE))

  has_standard_target <- !is.na(target$matched_standard_fk[[1L]])
  has_compound_target <- !is.na(target$matched_compound_fk[[1L]])
  if (!has_standard_target && !has_compound_target) return(invisible(FALSE))

  entity_type <- if (has_standard_target) "standard" else "compound"
  public_id <- if (has_standard_target) target$matched_standard_id[[1L]] else target$matched_compound_id[[1L]]
  target_is_valid <- !is.na(public_id) && DBI::dbGetQuery(
    conn,
    paste(
      "SELECT COUNT(*) AS n FROM duplicate_matches",
      "WHERE import_row_fk = ? AND matched_entity_type = ? AND matched_entity_public_id = ?"
    ),
    params = list(import_row_fk, entity_type, public_id)
  )$n[[1L]] > 0L

  if (!target_is_valid) {
    db_reset_row_review_decision(conn, import_row_fk, now)
    return(invisible(TRUE))
  }

  confidence <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT MAX(score) AS score FROM duplicate_matches",
      "WHERE import_row_fk = ? AND matched_entity_type = ? AND matched_entity_public_id = ?"
    ),
    params = list(import_row_fk, entity_type, public_id)
  )$score[[1L]]
  DBI::dbExecute(
    conn,
    "UPDATE standard_import_rows SET duplicate_confidence = ?, updated_at = ? WHERE id = ?",
    params = list(confidence, now, import_row_fk)
  )
  invisible(FALSE)
}

db_start_review_batch <- function(conn, batch_fk, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE import_batches SET status = 'review', review_started_at = COALESCE(review_started_at, ?),",
      "updated_at = ? WHERE id = ?"
    ),
    params = list(now, now, batch_fk)
  )
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE standard_import_rows SET review_status = 'needs_review', updated_at = ?",
      "WHERE import_batch_fk = ? AND validation_disposition = 'included' AND review_status = 'pending' AND deleted_at IS NULL"
    ),
    params = list(now, batch_fk)
  )
}

db_refresh_reviewed_at <- function(conn, batch_fk, now) {
  pending <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT COUNT(*) AS n FROM standard_import_rows",
      "WHERE import_batch_fk = ? AND validation_disposition = 'included' AND deleted_at IS NULL",
      "AND (review_status NOT IN ('approved', 'rejected') OR final_action IS NULL)"
    ),
    params = list(batch_fk)
  )$n[[1L]]
  DBI::dbExecute(
    conn,
    "UPDATE import_batches SET reviewed_at = ?, updated_at = ? WHERE id = ?",
    params = list(if (pending == 0L) now else NA_character_, now, batch_fk)
  )
  invisible(pending)
}

db_review_overview <- function(conn, batch_fk) {
  rows <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT sir.id, sir.import_row_id, sir.row_number, sir.source_record_id, sir.name AS input_name,",
      "sir.validation_disposition, sir.enrichment_status, sir.resolution_status, sir.review_status, sir.final_action,",
      "sir.identity_confidence, sir.duplicate_confidence, sir.classification_status, sir.review_note,",
      "sir.existing_compound_id, sir.existing_standard_id, sir.molecular_formula AS input_molecular_formula,",
      "sir.supplier, sir.catalog_number, sir.lot_number,",
      "sir.matched_compound_fk, sir.matched_standard_fk, cc.candidate_id, cc.preferred_name AS resolved_name,",
      "cc.pubchem_cid, cc.inchikey, cc.molecular_formula, cc.monoisotopic_mass, cc.class, cc.provider,",
      "(SELECT COUNT(*) FROM compound_candidates c2 WHERE c2.import_row_fk = sir.id) AS candidate_count,",
      "(SELECT COUNT(DISTINCT dm.matched_entity_type || ':' || dm.matched_entity_public_id) FROM duplicate_matches dm WHERE dm.import_row_fk = sir.id) AS duplicate_count,",
      "(SELECT COUNT(DISTINCT dm.matched_entity_public_id) FROM duplicate_matches dm WHERE dm.import_row_fk = sir.id AND dm.matched_entity_type = 'compound') AS compound_match_count,",
      "(SELECT COUNT(DISTINCT dm.matched_entity_public_id) FROM duplicate_matches dm WHERE dm.import_row_fk = sir.id AND dm.matched_entity_type = 'standard') AS standard_match_count,",
      "mc.compound_id AS matched_compound_id, ms.standard_id AS matched_standard_id",
      "FROM standard_import_rows sir",
      "LEFT JOIN compound_candidates cc ON cc.id = sir.selected_candidate_fk",
      "LEFT JOIN compounds mc ON mc.id = sir.matched_compound_fk",
      "LEFT JOIN standards ms ON ms.id = sir.matched_standard_fk",
      "WHERE sir.import_batch_fk = ? AND sir.deleted_at IS NULL ORDER BY sir.row_number"
    ),
    params = list(batch_fk)
  )
  list(rows = rows)
}

db_review_audit <- function(conn, import_row_id) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT event_type, actor, details_json, created_at FROM audit_events",
      "WHERE entity_type = 'standard_import_row' AND entity_public_id = ?",
      "ORDER BY created_at DESC, id DESC"
    ),
    params = list(import_row_id)
  )
}
