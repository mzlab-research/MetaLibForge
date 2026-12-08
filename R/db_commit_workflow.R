db_commit_batch <- function(conn, batch_id) {
  DBI::dbGetQuery(
    conn,
    "SELECT * FROM import_batches WHERE project_fk = 1 AND batch_type = 'standards' AND batch_id = ? AND deleted_at IS NULL",
    params = list(batch_id)
  )
}

db_commit_rows <- function(conn, batch_fk) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT sir.*, mc.compound_id AS matched_compound_id, ms.standard_id AS matched_standard_id,",
      "cc.candidate_id, cc.preferred_name AS candidate_name",
      "FROM standard_import_rows sir",
      "LEFT JOIN compounds mc ON mc.id = sir.matched_compound_fk AND mc.deleted_at IS NULL",
      "LEFT JOIN standards ms ON ms.id = sir.matched_standard_fk AND ms.deleted_at IS NULL",
      "LEFT JOIN compound_candidates cc ON cc.id = sir.selected_candidate_fk",
      "WHERE sir.import_batch_fk = ? AND sir.deleted_at IS NULL ORDER BY sir.row_number"
    ),
    params = list(batch_fk)
  )
}

db_active_standard_count <- function(conn) {
  DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM standards WHERE deleted_at IS NULL")$n[[1L]]
}

commit_resolved_mass <- function(fields, row) {
  formula <- fields$molecular_formula %||% row$molecular_formula[[1L]]
  exact_mass <- fields$monoisotopic_mass %||% row$exact_mass[[1L]]
  resolved_monoisotopic_mass(formula, exact_mass)
}

db_insert_commit_compound <- function(conn, fields, identity_confidence, row, now) {
  compound_id <- next_public_id(conn, "COMPOUND")
  purity_unit <- trim_to_null(row$purity_unit[[1L]])
  if (is.null(purity_unit) && !is.null(trim_to_null(row$purity_value[[1L]]))) purity_unit <- "%"
  metabolite_type <- canonical_metabolite_type(row$metabolite_type[[1L]])
  if (is.na(metabolite_type)) metabolite_type <- "standards"
  mass <- commit_resolved_mass(fields, row)
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO compounds(",
      "compound_id, project_fk, preferred_name, uploaded_name, synonym, cas_id, pubchem_cid, inchikey,",
      "canonical_smiles, isomeric_smiles, inchi, molecular_formula, monoisotopic_mass, molecular_weight,",
      "hmdb_id, kegg_id, chebi_id, lipidmaps_id, kingdom, superclass, class, subclass, direct_parent,",
      "identity_confidence, supplier, purity_value, purity_unit, standard_storage_condition,",
      "solution_name, concentration_value, concentration_unit, solvent, preparation_date,",
      "solution_storage_condition, notes, metabolite_type, review_status, created_at, updated_at",
      ") VALUES (",
      "?, 1, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?,",
      "?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?,",
      "'approved', ?, ?)"
    ),
    params = list(
      compound_id, db_text(fields$preferred_name),
      db_text(trim_to_null(row$name[[1L]]) %||% fields$preferred_name),
      db_text(fields$synonym), db_text(fields$cas_id),
      db_text(fields$pubchem_cid), db_text(fields$inchikey), db_text(fields$canonical_smiles),
      db_text(fields$isomeric_smiles), db_text(fields$inchi), db_text(fields$molecular_formula),
      db_number(mass), db_number(fields$molecular_weight %||% mass), db_text(fields$hmdb_id),
      db_text(fields$kegg_id), db_text(fields$chebi_id), db_text(fields$lipidmaps_id), db_text(fields$kingdom),
      db_text(fields$superclass), db_text(fields$class), db_text(fields$subclass), db_text(fields$direct_parent),
      identity_confidence %||% NA_real_,
      db_text(row$supplier[[1L]]), db_number(row$purity_value[[1L]]), db_text(purity_unit),
      db_text(row$standard_storage_condition[[1L]]), db_text(row$solution_name[[1L]]),
      db_number(row$concentration_value[[1L]]), db_text(row$concentration_unit[[1L]]),
      db_text(row$solvent[[1L]]), db_text(row$preparation_date[[1L]]),
      db_text(row$solution_storage_condition[[1L]]), db_text(row$notes[[1L]]),
      metabolite_type, now, now
    )
  )
  row_id <- DBI::dbGetQuery(conn, "SELECT id FROM compounds WHERE compound_id = ?", params = list(compound_id))
  list(id = row_id$id[[1L]], compound_id = compound_id)
}

db_find_compound_by_preferred_name <- function(conn, preferred_name) {
  name <- trim_to_null(preferred_name)
  if (is.null(name)) return(data.frame())
  DBI::dbGetQuery(
    conn,
    "SELECT id, compound_id, preferred_name, metabolite_type FROM compounds WHERE project_fk = 1 AND preferred_name = ? AND deleted_at IS NULL",
    params = list(name)
  )
}

db_update_compound_metabolite_type <- function(conn, compound_fk, metabolite_type, now) {
  if (is.null(trim_to_null(metabolite_type))) return(invisible())
  DBI::dbExecute(
    conn,
    "UPDATE compounds SET metabolite_type = ?, updated_at = ? WHERE id = ?",
    params = list(metabolite_type, now, compound_fk)
  )
}

commit_imported_reference_rt <- function(conn, compound_fk, row, now) {
  raw <- trim_to_null(row$reference_rt_min[[1L]])
  if (is.null(raw)) return(invisible())
  rt <- suppressWarnings(as.numeric(raw))
  if (!is.finite(rt) || rt < 0) return(invisible())
  method <- db_get_active_method(conn)
  modes <- db_get_acquisition_modes(conn, method$id[[1L]])
  for (mode in modes) {
    db_upsert_reference_rt(
      conn, compound_fk, method$id[[1L]], mode, rt, now, source_type = "imported"
    )
  }
}

db_set_commit_row_result <- function(conn, import_row_fk, compound_fk, standard_fk, solution_fk, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE standard_import_rows SET committed_compound_fk = ?, committed_standard_fk = ?,",
      "committed_solution_fk = ?, committed_at = ?, updated_at = ? WHERE id = ?"
    ),
    params = list(
      compound_fk %||% NA_integer_, standard_fk %||% NA_integer_, solution_fk %||% NA_integer_,
      now, now, import_row_fk
    )
  )
}

db_latest_import_field_provenance <- function(conn, import_row_fk, field_name) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT source, source_identifier FROM field_provenance",
      "WHERE import_row_fk = ? AND entity_type = 'import_row' AND field_name = ?",
      "ORDER BY CASE source WHEN 'manual' THEN 1 ELSE 2 END, updated_at DESC, id DESC LIMIT 1"
    ),
    params = list(import_row_fk, field_name)
  )
}

db_commit_compound_provenance <- function(conn, batch_fk, import_row_fk, compound_id, actor, now) {
  values <- db_get_review_field_values(conn, import_row_fk)
  if (!nrow(values)) return(invisible(0L))
  for (i in seq_len(nrow(values))) {
    source_identifier <- trim_to_null(values$source_identifier[[i]]) %||%
      paste0("commit:", import_row_fk, ":", values$field_name[[i]], ":", values$source[[i]])
    provenance_fk <- db_upsert_review_source_provenance(
      conn, batch_fk, import_row_fk, values$field_name[[i]], NA_character_, NA_character_, NA_character_,
      values$final_value[[i]], values$source[[i]], source_identifier, NA_real_, actor, now
    )
    DBI::dbExecute(
      conn,
      paste(
        "UPDATE field_provenance SET entity_public_id = ?, final_value = ?, selected_by = ?,",
        "selected_at = COALESCE(selected_at, ?), updated_at = ? WHERE id = ?"
      ),
      params = list(compound_id, db_text(values$final_value[[i]]), actor, now, now, provenance_fk)
    )
    DBI::dbExecute(
      conn,
      "UPDATE review_field_values SET provenance_fk = ?, updated_at = ? WHERE id = ?",
      params = list(provenance_fk, now, values$id[[i]])
    )
  }
  invisible(nrow(values))
}

db_commit_input_provenance <- function(conn, batch_fk, row, entity_type, entity_public_id,
                                       field_map, actor, now) {
  for (formal_field in names(field_map)) {
    input_field <- field_map[[formal_field]]
    value <- trim_to_null(row[[input_field]][[1L]])
    if (is.null(value)) next
    source_record <- db_latest_import_field_provenance(conn, row$id[[1L]], input_field)
    source <- if (nrow(source_record)) source_record$source[[1L]] else "input"
    source_identifier <- if (nrow(source_record)) trim_to_null(source_record$source_identifier[[1L]]) else NULL
    source_identifier <- source_identifier %||% paste0(row$import_row_id[[1L]], ":", input_field)
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO field_provenance(",
        "import_batch_fk, import_row_fk, entity_type, entity_public_id, field_name, input_value, final_value,",
        "source, source_identifier, selected_by, selected_at, created_at, updated_at",
        ") VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
        "ON CONFLICT(import_row_fk, entity_type, field_name, source, source_identifier) DO UPDATE SET",
        "entity_public_id = excluded.entity_public_id, final_value = excluded.final_value,",
        "selected_by = excluded.selected_by, selected_at = excluded.selected_at, updated_at = excluded.updated_at"
      ),
      params = list(
        batch_fk, row$id[[1L]], entity_type, entity_public_id, formal_field, value, value,
        source, source_identifier, actor, now, now, now
      )
    )
  }
}

db_finish_commit_batch <- function(conn, batch_fk, summary, actor, now) {
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE import_batches SET status = 'committed', commit_started_at = COALESCE(commit_started_at, ?),",
      "committed_at = ?, committed_by = ?, commit_summary_json = ?, updated_at = ? WHERE id = ?"
    ),
    params = list(
      now, now, actor, jsonlite::toJSON(summary, auto_unbox = TRUE, null = "null"), now, batch_fk
    )
  )
}

db_commit_results <- function(conn, batch_fk) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT sir.import_row_id, sir.row_number, sir.name, sir.final_action, sir.review_status, sir.committed_at,",
      "c.compound_id, s.standard_id, ss.solution_id",
      "FROM standard_import_rows sir",
      "LEFT JOIN compounds c ON c.id = sir.committed_compound_fk",
      "LEFT JOIN standards s ON s.id = sir.committed_standard_fk",
      "LEFT JOIN standard_solutions ss ON ss.id = sir.committed_solution_fk",
      "WHERE sir.import_batch_fk = ? AND sir.deleted_at IS NULL ORDER BY sir.row_number"
    ),
    params = list(batch_fk)
  )
}
