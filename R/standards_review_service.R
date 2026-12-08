review_eligibility <- function(project_root, batch_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_review_batch(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  rows <- db_get_standard_import_rows(conn, batch$id[[1L]])
  included <- rows[rows$validation_disposition == "included", , drop = FALSE]
  reasons <- character()
  if (batch$status[[1L]] %in% c("committed", "cancelled")) reasons <- c(reasons, "A submitted or cancelled batch cannot be reviewed.")
  if (is.na(batch$validated_at[[1L]])) reasons <- c(reasons, "Validate must be finished first.")
  if (!nrow(included)) reasons <- c(reasons, "No included records.")
  if (any(included$enrichment_status %in% c("pending", "running"))) reasons <- c(reasons, "Some records have not finished Enrich.")
  if (identical(batch$enrichment_progress_status[[1L]], "running")) reasons <- c(reasons, "A background enrichment task is still running.")
  list(eligible = !length(reasons), reasons = reasons, batch = batch, included = nrow(included))
}

review_candidate_provenance <- function(conn, batch_fk, row, candidate, now) {
  candidate_list <- as.list(candidate[1L, , drop = FALSE])
  db_insert_suggested_provenance(conn, batch_fk, row$id[[1L]], candidate_list, row, now)
}

candidate_field_source <- function(candidate, field) {
  if (field %in% c("kingdom", "superclass", "class", "subclass", "direct_parent") &&
      identical(candidate$classification_status[[1L]], "complete")) return("classyfire")
  candidate$provider[[1L]]
}

candidate_field_source_identifier <- function(candidate, field) {
  if (candidate_field_source(candidate, field) == "classyfire") candidate$inchikey[[1L]] else candidate$source_identifier[[1L]]
}

find_candidate_provenance <- function(conn, import_row_fk, field, source, source_identifier) {
  row <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT id FROM field_provenance WHERE import_row_fk = ? AND entity_type = 'compound'",
      "AND field_name = ? AND source = ? AND COALESCE(source_identifier, '') = COALESCE(?, '')",
      "ORDER BY id DESC LIMIT 1"
    ),
    params = list(import_row_fk, field, source, db_text(source_identifier))
  )
  if (nrow(row)) row$id[[1L]] else NA_integer_
}

initialize_review_fields_from_candidate <- function(conn, batch_fk, row, candidate, reviewer, now) {
  input_map <- review_input_field_map()
  for (field in review_compound_fields()) {
    candidate_value <- trim_to_null(candidate[[field]][[1L]])
    input_field <- unname(input_map[field])
    input_value <- if (length(input_field) && input_field %in% names(row)) trim_to_null(row[[input_field]][[1L]]) else NULL
    final_value <- candidate_value %||% input_value
    if (is.null(final_value)) next
    source <- if (!is.null(candidate_value)) candidate_field_source(candidate, field) else "input"
    source_id <- if (!is.null(candidate_value)) candidate_field_source_identifier(candidate, field) else row$import_row_id[[1L]]
    provenance_fk <- find_candidate_provenance(conn, row$id[[1L]], field, source, source_id)
    db_upsert_review_field_value(
      conn, row$id[[1L]], field, final_value, source, source_id, provenance_fk,
      reviewer, now, overwrite_sources = c("input", "project", "pubchem", "cir", "classyfire", "system")
    )
    db_mark_provenance_selected(conn, provenance_fk, final_value, reviewer, now)
  }
}

select_standard_candidate <- function(project_root, batch_id, import_row_id, candidate_id,
                                      reviewer = "user", note = NULL) {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_review_batch(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  row <- db_get_review_row(conn, batch$id[[1L]], import_row_id)
  if (nrow(row) != 1L) stop("Cannot find the staging record.", call. = FALSE)
  candidate <- db_get_review_candidate(conn, row$id[[1L]], candidate_id)
  if (nrow(candidate) != 1L) stop("The selected Candidate does not belong to this record.", call. = FALSE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    db_mark_candidate_selected(conn, row$id[[1L]], candidate$id[[1L]], reviewer, note, now)
    db_update_row_selected_candidate(conn, row$id[[1L]], candidate, now)
    review_candidate_provenance(conn, batch$id[[1L]], row, candidate, now)
    initialize_review_fields_from_candidate(conn, batch$id[[1L]], row, candidate, reviewer, now)
    run_standard_duplicate_check_conn(conn, row, now, preserve_decisions = FALSE)
    db_refresh_reviewed_at(conn, batch$id[[1L]], now)
    db_insert_audit(conn, "review_candidate_selected", "standard_import_row", import_row_id,
                    list(candidate_id = candidate_id, note = note), reviewer)
  })
  get_standard_review(project_root, batch_id, import_row_id)
}

resolved_monoisotopic_mass <- function(formula, exact_mass = NULL) {
  formula <- trim_to_null(formula)
  if (!is.null(formula)) {
    calculated <- tryCatch({
      as.numeric(MetaboCoreUtils::calculateMass(MetaboCoreUtils::standardizeFormula(formula)))
    }, error = function(e) NA_real_, warning = function(w) NA_real_)
    if (is.finite(calculated) && calculated > 0) return(calculated)
  }
  raw <- trim_to_null(exact_mass)
  if (is.null(raw)) return(NA_real_)
  value <- suppressWarnings(as.numeric(raw))
  if (is.finite(value) && value > 0) value else NA_real_
}

manual_candidate_values <- function(row) {
  mass <- resolved_monoisotopic_mass(row$molecular_formula[[1L]], row$exact_mass[[1L]])
  list(
    provider = "manual", source_identifier = row$import_row_id[[1L]], preferred_name = row$name[[1L]],
    synonym = row$synonym[[1L]], synonyms_json = jsonlite::toJSON(character(), auto_unbox = FALSE),
    cas_id = row$cas_id[[1L]], pubchem_cid = row$pubchem_cid[[1L]], inchikey = row$inchikey[[1L]],
    canonical_smiles = row$smiles[[1L]], isomeric_smiles = row$smiles[[1L]], inchi = NA_character_,
    molecular_formula = row$molecular_formula[[1L]], monoisotopic_mass = mass, molecular_weight = mass,
    hmdb_id = row$hmdb_id[[1L]], kegg_id = row$kegg_id[[1L]], chebi_id = row$chebi_id[[1L]],
    lipidmaps_id = row$lipidmaps_id[[1L]], kingdom = NA_character_, superclass = NA_character_,
    class = row$class[[1L]], subclass = NA_character_, direct_parent = NA_character_,
    match_evidence_json = jsonlite::toJSON(list(manual_identity = TRUE, source = "uploaded values"), auto_unbox = TRUE),
    confidence = 1, selected = 0L, cache_entry_fk = NA_integer_,
    alternative_parents_json = "[]", classification_status = "not_available",
    classification_error = NA_character_, classyfire_cache_entry_fk = NA_integer_
  )
}

create_manual_review_candidate <- function(project_root, batch_id, import_row_id,
                                           reviewer = "user", note = NULL) {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_review_batch(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  row <- db_get_review_row(conn, batch$id[[1L]], import_row_id)
  if (nrow(row) != 1L) stop("Cannot find the staging record.", call. = FALSE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    created <- ensure_default_manual_candidate_conn(
      conn, batch$id[[1L]], row, reviewer, now,
      note = note, force = TRUE
    )
    if (is.null(created)) stop("Cannot create a manual Candidate.", call. = FALSE)
    db_insert_audit(conn, "review_manual_candidate_created", "standard_import_row", import_row_id,
                    list(candidate_id = created$candidate_id, note = note), reviewer)
  })
  get_standard_review(project_root, batch_id, import_row_id)
}

validate_review_field <- function(field_name, value) {
  value <- trim_to_null(value)
  if (is.null(value)) return(NULL)
  if (field_name == "inchikey") {
    value <- normalize_inchikey(value)
    if (is.na(value) || !valid_inchikey(value)) stop("InChIKey format is incorrect.", call. = FALSE)
    return(value)
  }
  if (field_name == "cas_id" && !valid_cas_number(value)) stop("CAS format or checksum is incorrect.", call. = FALSE)
  if (field_name == "pubchem_cid" && !valid_positive_integer_text(value)) stop("PubChem CID must be a positive integer.", call. = FALSE)
  if (field_name %in% c("monoisotopic_mass", "molecular_weight") && !valid_numeric_text(value, 0, Inf)) stop(field_name, " must be a non-negative number.", call. = FALSE)
  value
}

save_review_field_values <- function(project_root, batch_id, import_row_id, values,
                                     reviewer = "user") {
  if (is.null(names(values)) || any(!names(values) %in% review_compound_fields())) stop("Contains fields that cannot be reviewed.", call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_review_batch(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  row <- db_get_review_row(conn, batch$id[[1L]], import_row_id)
  if (nrow(row) != 1L) stop("Cannot find the staging record.", call. = FALSE)
  if (is.na(row$selected_candidate_fk[[1L]])) stop("Select a Candidate first, or create a manual Candidate.", call. = FALSE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    for (field in names(values)) {
      final_value <- validate_review_field(field, values[[field]])
      current <- db_get_review_field_value(conn, row$id[[1L]], field)
      old_value <- if (nrow(current)) current$final_value[[1L]] else NA_character_
      provenance <- db_insert_review_manual_provenance(
        conn, batch$id[[1L]], row$id[[1L]], field, old_value, final_value, reviewer, now
      )
      db_upsert_review_field_value(conn, row$id[[1L]], field, final_value, "manual",
                                   provenance$source_identifier, provenance$id, reviewer, now)
    }
    row <- db_get_review_row(conn, batch$id[[1L]], import_row_id)
    run_standard_duplicate_check_conn(conn, row, now, preserve_decisions = FALSE)
    db_refresh_reviewed_at(conn, batch$id[[1L]], now)
    db_insert_audit(conn, "review_fields_edited", "standard_import_row", import_row_id,
                    list(fields = names(values)), reviewer)
  })
  get_standard_review(project_root, batch_id, import_row_id)
}

select_review_field_source <- function(project_root, batch_id, import_row_id, field_name,
                                       source_choice, reviewer = "user") {
  if (!field_name %in% review_compound_fields()) stop("Contains fields that cannot be reviewed.", call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_review_batch(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  row <- db_get_review_row(conn, batch$id[[1L]], import_row_id)
  if (nrow(row) != 1L) stop("Cannot find the staging record.", call. = FALSE)
  comparison <- review_field_comparison(conn, row)
  field <- comparison[comparison$field_name == field_name, , drop = FALSE]
  if (nrow(field) != 1L) stop("Cannot find the field to review.", call. = FALSE)

  named_candidate_id <- if (startsWith(source_choice, "candidate:")) {
    sub("^candidate:", "", source_choice)
  } else {
    NULL
  }
  if (is.null(named_candidate_id) && !source_choice %in% c("input", "candidate", "project")) {
    stop("Invalid field source.", call. = FALSE)
  }

  candidate <- if (!is.null(named_candidate_id)) {
    db_get_review_candidate(conn, row$id[[1L]], named_candidate_id)
  } else if (!is.na(row$selected_candidate_fk[[1L]])) {
    DBI::dbGetQuery(conn, "SELECT * FROM compound_candidates WHERE id = ?", params = list(row$selected_candidate_fk[[1L]]))
  } else {
    data.frame()
  }
  if (!is.null(named_candidate_id) && nrow(candidate) != 1L) stop("The selected Candidate does not belong to this record.", call. = FALSE)

  value <- if (!is.null(named_candidate_id)) {
    trim_to_null(candidate[[field_name]][[1L]])
  } else {
    switch(
      source_choice,
      input = trim_to_null(field$input_value[[1L]]),
      candidate = trim_to_null(field$suggested_value[[1L]]),
      project = trim_to_null(field$existing_value[[1L]])
    )
  }
  if (is.null(value)) stop("The selected source has no usable value.", call. = FALSE)
  value <- validate_review_field(field_name, value)

  stored_source <- if (!is.null(named_candidate_id)) {
    candidate_field_source(candidate, field_name)
  } else {
    switch(
      source_choice,
      input = "input",
      candidate = candidate_field_source(candidate, field_name),
      project = "project"
    )
  }
  source_identifier <- if (!is.null(named_candidate_id)) {
    candidate_field_source_identifier(candidate, field_name)
  } else {
    switch(
      source_choice,
      input = row$import_row_id[[1L]],
      candidate = candidate_field_source_identifier(candidate, field_name),
      project = field$existing_record_id[[1L]]
    )
  }
  confidence <- if ((!is.null(named_candidate_id) || identical(source_choice, "candidate")) && nrow(candidate)) {
    candidate$confidence[[1L]]
  } else {
    NA_real_
  }
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    provenance_fk <- db_upsert_review_source_provenance(
      conn, batch$id[[1L]], row$id[[1L]], field_name,
      field$input_value[[1L]], value, field$existing_value[[1L]],
      value, stored_source, source_identifier, confidence, reviewer, now
    )
    db_upsert_review_field_value(
      conn, row$id[[1L]], field_name, value, stored_source, source_identifier,
      provenance_fk, reviewer, now
    )
    row <- db_get_review_row(conn, batch$id[[1L]], import_row_id)
    run_standard_duplicate_check_conn(conn, row, now, preserve_decisions = FALSE)
    db_refresh_reviewed_at(conn, batch$id[[1L]], now)
    db_insert_audit(
      conn, "review_field_source_selected", "standard_import_row", import_row_id,
      list(field = field_name, source_choice = source_choice, stored_source = stored_source,
           source_identifier = source_identifier), reviewer
    )
  })
  get_standard_review(project_root, batch_id, import_row_id)
}

set_review_duplicate_target <- function(project_root, batch_id, import_row_id, entity_type,
                                        public_id, reviewer = "user", note = NULL) {
  if (!identical(entity_type, "compound")) stop("Import only adds compounds and cannot link or update an existing Standard.", call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_review_batch(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  row <- db_get_review_row(conn, batch$id[[1L]], import_row_id)
  if (nrow(row) != 1L) stop("Cannot find the staging record.", call. = FALSE)
  decision <- "link"
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    db_set_duplicate_decision(conn, row$id[[1L]], entity_type, public_id, decision, note, reviewer, now)
    db_apply_duplicate_target(conn, row$id[[1L]], entity_type, public_id, now)
    db_set_review_decision(conn, row$id[[1L]], NULL, "needs_review", NULL, reviewer, now)
    db_refresh_reviewed_at(conn, batch$id[[1L]], now)
    db_insert_audit(conn, "review_duplicate_target_selected", "standard_import_row", import_row_id,
                    list(entity_type = entity_type, public_id = public_id, decision = decision), reviewer)
  })
  get_standard_review(project_root, batch_id, import_row_id)
}

review_strong_compound_duplicate <- function(matches) {
  any(matches$matched_entity_type == "compound" & matches$match_type %in% c(
    "existing_id", "exact_structure", "same_pubchem", "same_normalized_structure"
  ))
}

recommended_standard_review_action <- function(detail, compound_target = NULL, standard_target = NULL) {
  # compound_target and standard_target are ignored: review never links or updates.
  if (review_strong_compound_duplicate(detail$duplicates)) {
    return(list(action = NULL, target_type = NULL, target_id = NULL))
  }
  list(action = "add_new", target_type = NULL, target_id = NULL)
}

selected_review_candidate_id <- function(detail) {
  selected <- detail$candidates[detail$candidates$selected == 1L, , drop = FALSE]
  if (!nrow(selected)) return(NULL)
  trim_to_null(selected$candidate_id[[1L]])
}

approve_recommended_standard_review <- function(project_root, batch_id, import_row_id,
                                                compound_target = NULL, standard_target = NULL,
                                                reviewer = "user", note = NULL, candidate_id = NULL) {
  detail <- get_standard_review(project_root, batch_id, import_row_id)
  wanted <- trim_to_null(candidate_id)
  if (!is.null(wanted) && !identical(selected_review_candidate_id(detail), wanted)) {
    select_standard_candidate(project_root, batch_id, import_row_id, wanted, reviewer = reviewer)
    detail <- get_standard_review(project_root, batch_id, import_row_id)
  }
  recommendation <- recommended_standard_review_action(detail, compound_target, standard_target)
  if (!identical(recommendation$action, "add_new")) {
    stop("Strong Compound duplicates block auto-approval of a new record. Import only adds compounds; Skip or Reject.", call. = FALSE)
  }
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_review_batch(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  row <- db_get_review_row(conn, batch$id[[1L]], import_row_id)
  if (nrow(row) != 1L) stop("Cannot find the staging record.", call. = FALSE)
  fields <- review_final_values_as_list(conn, row$id[[1L]])
  if (is.na(row$selected_candidate_fk[[1L]])) stop("Select or create a Candidate first.", call. = FALSE)
  if (is.null(trim_to_null(fields$preferred_name))) stop("Final preferred_name cannot be empty.", call. = FALSE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    db_clear_duplicate_target(conn, row$id[[1L]], now)
    db_clear_duplicate_decisions(conn, row$id[[1L]], now)
    db_set_review_decision(
      conn, row$id[[1L]], recommendation$action, "approved",
      trim_to_null(note), reviewer, now
    )
    db_refresh_reviewed_at(conn, batch$id[[1L]], now)
    db_insert_audit(
      conn, "review_decision_saved", "standard_import_row", import_row_id,
      list(final_action = recommendation$action, note = trim_to_null(note)), reviewer
    )
  })
  list(
    recommendation = recommendation,
    review = get_standard_review(project_root, batch_id, import_row_id)
  )
}

set_standard_review_decision <- function(project_root, batch_id, import_row_id, final_action,
                                         reviewer = "user", note = NULL) {
  allowed <- c("add_new", "skip", "reject")
  if (!final_action %in% allowed) stop("Invalid review decision.", call. = FALSE)
  note <- trim_to_null(note)
  if (final_action == "reject" && is.null(note)) stop("A reason is required when Rejecting.", call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_review_batch(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  row <- db_get_review_row(conn, batch$id[[1L]], import_row_id)
  if (nrow(row) != 1L) stop("Cannot find the staging record.", call. = FALSE)
  matches <- db_get_duplicate_matches(conn, row$id[[1L]])
  fields <- review_final_values_as_list(conn, row$id[[1L]])
  if (final_action == "add_new") {
    if (is.na(row$selected_candidate_fk[[1L]])) stop("Select or create a Candidate first.", call. = FALSE)
    if (is.null(trim_to_null(fields$preferred_name))) stop("Final preferred_name cannot be empty.", call. = FALSE)
    if (review_strong_compound_duplicate(matches)) {
      stop("Strong Compound duplicate evidence blocks Add new; Skip or Reject.", call. = FALSE)
    }
  }
  now <- utc_now()
  review_status <- if (final_action == "reject") "rejected" else "approved"
  DBI::dbWithTransaction(conn, {
    db_clear_duplicate_target(conn, row$id[[1L]], now)
    db_clear_duplicate_decisions(conn, row$id[[1L]], now)
    db_set_review_decision(conn, row$id[[1L]], final_action, review_status, note, reviewer, now)
    db_refresh_reviewed_at(conn, batch$id[[1L]], now)
    db_insert_audit(conn, "review_decision_saved", "standard_import_row", import_row_id,
                    list(final_action = final_action, note = note), reviewer)
  })
  get_standard_review(project_root, batch_id, import_row_id)
}

refresh_manual_uploaded_confidence_conn <- function(conn, row, now) {
  if (is.na(row$selected_candidate_fk[[1L]])) return(invisible())
  candidate <- DBI::dbGetQuery(
    conn, "SELECT id, provider, confidence FROM compound_candidates WHERE id = ?",
    params = list(row$selected_candidate_fk[[1L]])
  )
  if (!nrow(candidate) || !identical(candidate$provider[[1L]], "manual")) return(invisible())
  current <- suppressWarnings(as.numeric(candidate$confidence[[1L]]))
  if (isTRUE(current == 1)) return(invisible())
  DBI::dbExecute(
    conn, "UPDATE compound_candidates SET confidence = 1, updated_at = ? WHERE id = ?",
    params = list(now, candidate$id[[1L]])
  )
  DBI::dbExecute(
    conn, "UPDATE standard_import_rows SET identity_confidence = 1, updated_at = ? WHERE id = ?",
    params = list(now, row$id[[1L]])
  )
  invisible()
}

ensure_default_manual_candidate_conn <- function(conn, batch_fk, row, reviewer, now,
                                                 note = NULL, force = FALSE) {
  auto_select <- TRUE
  if (!isTRUE(force)) {
    if (!row$resolution_status[[1L]] %in% c("conflict", "not_found", "ambiguous")) return(NULL)
    if (row$review_status[[1L]] %in% c("approved", "rejected") ||
        identical(row$final_action[[1L]], "skip")) {
      return(NULL)
    }
    auto_select <- identical(row$resolution_status[[1L]], "conflict") ||
      identical(row$resolution_status[[1L]], "not_found")
    if (auto_select && !is.na(row$selected_candidate_fk[[1L]])) return(NULL)
  }
  existing <- DBI::dbGetQuery(
    conn,
    "SELECT * FROM compound_candidates WHERE import_row_fk = ? AND provider = 'manual' ORDER BY id LIMIT 1",
    params = list(row$id[[1L]])
  )
  if (nrow(existing)) {
    current <- suppressWarnings(as.numeric(existing$confidence[[1L]]))
    if (!isTRUE(current == 1)) {
      DBI::dbExecute(
        conn, "UPDATE compound_candidates SET confidence = 1, updated_at = ? WHERE id = ?",
        params = list(now, existing$id[[1L]])
      )
      existing$confidence[[1L]] <- 1
    }
    candidate <- existing
  } else {
    inserted <- db_insert_compound_candidate(conn, row$id[[1L]], manual_candidate_values(row), now)
    candidate <- db_get_review_candidate(conn, row$id[[1L]], inserted$candidate_id)
  }
  if (!isTRUE(auto_select) && !isTRUE(force)) {
    return(list(id = candidate$id[[1L]], candidate_id = candidate$candidate_id[[1L]]))
  }
  db_mark_candidate_selected(conn, row$id[[1L]], candidate$id[[1L]], reviewer, note, now)
  db_update_row_selected_candidate(conn, row$id[[1L]], candidate, now)
  review_candidate_provenance(conn, batch_fk, row, candidate, now)
  initialize_review_fields_from_candidate(conn, batch_fk, row, candidate, reviewer, now)
  run_standard_duplicate_check_conn(conn, row, now, preserve_decisions = FALSE)
  db_refresh_reviewed_at(conn, batch_fk, now)
  list(id = candidate$id[[1L]], candidate_id = candidate$candidate_id[[1L]])
}

start_standard_review <- function(project_root, batch_id) {
  eligibility <- review_eligibility(project_root, batch_id)
  if (!eligibility$eligible) stop(paste(eligibility$reasons, collapse = " "), call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch_fk <- eligibility$batch$id[[1L]]
  rows <- db_get_standard_import_rows(conn, batch_fk)
  rows <- rows[rows$validation_disposition == "included", , drop = FALSE]
  already_started <- !is.na(eligibility$batch$review_started_at[[1L]]) &&
    nzchar(eligibility$batch$review_started_at[[1L]])
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    db_start_review_batch(conn, batch_fk, now)
    for (i in seq_len(nrow(rows))) {
      row <- rows[i, , drop = FALSE]
      created <- ensure_default_manual_candidate_conn(conn, batch_fk, row, "system", now)
      selected_after <- created
      if (!is.null(created) && identical(row$resolution_status[[1L]], "ambiguous") &&
          is.na(row$selected_candidate_fk[[1L]])) {
        selected_after <- NULL
      }
      if (is.null(selected_after) && !already_started && !is.na(row$selected_candidate_fk[[1L]])) {
        candidate <- DBI::dbGetQuery(conn, "SELECT * FROM compound_candidates WHERE id = ?", params = list(row$selected_candidate_fk[[1L]]))
        review_candidate_provenance(conn, batch_fk, row, candidate, now)
        initialize_review_fields_from_candidate(conn, batch_fk, row, candidate, "system", now)
      }
      if (is.null(selected_after)) {
        run_standard_duplicate_check_conn(conn, row, now, preserve_decisions = already_started)
      }
      current <- db_get_review_row(conn, batch_fk, row$import_row_id[[1L]])
      refresh_manual_uploaded_confidence_conn(conn, current, now)
    }
    db_refresh_reviewed_at(conn, batch_fk, now)
    db_insert_audit(conn, "standards_review_started", "import_batch", batch_id, list(rows = nrow(rows)))
  })
  get_standard_review(project_root, batch_id)
}

review_field_comparison <- function(conn, row) {
  candidate <- selected_candidate_as_list(conn, row$id[[1L]]) %||% list()
  final <- db_get_review_field_values(conn, row$id[[1L]])
  final_map <- if (nrow(final)) stats::setNames(split(final, seq_len(nrow(final))), final$field_name) else list()
  existing <- list()
  existing_record_id <- NA_character_
  existing_record_status <- NA_character_
  if (!is.na(row$matched_compound_fk[[1L]])) {
    record <- DBI::dbGetQuery(conn, "SELECT * FROM compounds WHERE id = ?", params = list(row$matched_compound_fk[[1L]]))
    if (nrow(record)) {
      existing <- as.list(record[1L, , drop = FALSE])
      existing_record_id <- record$compound_id[[1L]]
      existing_record_status <- "selected"
    }
  } else {
    matches <- db_get_duplicate_matches(conn, row$id[[1L]])
    suggested_id <- best_duplicate_compound_id(matches)
    if (!is.null(suggested_id)) {
      record <- DBI::dbGetQuery(
        conn,
        "SELECT * FROM compounds WHERE project_fk = 1 AND compound_id = ? AND deleted_at IS NULL",
        params = list(suggested_id)
      )
      if (nrow(record)) {
        existing <- as.list(record[1L, , drop = FALSE])
        existing_record_id <- record$compound_id[[1L]]
        existing_record_status <- "suggested"
      }
    }
  }
  input_map <- review_input_field_map()
  data.frame(
    field_name = review_compound_fields(),
    input_value = vapply(review_compound_fields(), function(field) {
      input_field <- unname(input_map[field])
      if (length(input_field) && input_field %in% names(row)) row[[input_field]][[1L]] else NA_character_
    }, character(1L)),
    suggested_value = vapply(review_compound_fields(), function(field) as.character(candidate[[field]] %||% NA_character_), character(1L)),
    existing_value = vapply(review_compound_fields(), function(field) as.character(existing[[field]] %||% NA_character_), character(1L)),
    final_value = vapply(review_compound_fields(), function(field) {
      value <- final_map[[field]]
      if (is.null(value)) NA_character_ else value$final_value[[1L]]
    }, character(1L)),
    final_source = vapply(review_compound_fields(), function(field) {
      value <- final_map[[field]]
      if (is.null(value)) NA_character_ else value$source[[1L]]
    }, character(1L)),
    existing_record_id = existing_record_id,
    existing_record_status = existing_record_status,
    stringsAsFactors = FALSE
  )
}

review_identity_evidence_fields <- function() {
  c("preferred_name", "molecular_formula", "monoisotopic_mass", "inchikey", "pubchem_cid", "cas_id")
}

review_identity_uploaded_value <- function(row, field) {
  input_map <- review_input_field_map()
  input_field <- unname(input_map[field])
  if (!length(input_field) || !input_field %in% names(row)) return(NA_character_)
  value <- row[[input_field]][[1L]]
  if (is.null(value) || length(value) != 1L || is.na(value) || !nzchar(trimws(as.character(value)))) {
    return(NA_character_)
  }
  trimws(as.character(value))
}

review_identity_candidate_value <- function(candidates, field, index) {
  if (!field %in% names(candidates)) return(NA_character_)
  value <- candidates[[field]][[index]]
  if (is.null(value) || length(value) != 1L || is.na(value) || !nzchar(trimws(as.character(value)))) {
    return(NA_character_)
  }
  trimws(as.character(value))
}

review_identity_evidence <- function(row, candidates) {
  fields <- review_identity_evidence_fields()
  comparison <- data.frame(
    field = fields,
    uploaded = vapply(fields, function(field) review_identity_uploaded_value(row, field), character(1L)),
    stringsAsFactors = FALSE
  )
  n_candidates <- if (is.null(candidates) || !nrow(candidates)) 0L else nrow(candidates)
  if (n_candidates) {
    for (i in seq_len(n_candidates)) {
      comparison[[paste0("candidate_", i)]] <- vapply(
        fields,
        function(field) review_identity_candidate_value(candidates, field, i),
        character(1L)
      )
    }
  }
  conflict_fields <- character()
  if (n_candidates) {
    for (i in seq_len(n_candidates)) {
      conflict_fields <- union(
        conflict_fields,
        candidate_identifier_conflicts(as.list(candidates[i, , drop = FALSE]), row)
      )
    }
  }
  comparison$mismatch <- comparison$field %in% conflict_fields
  message <- trim_to_null(row$enrichment_message[[1L]]) %||% ""
  if (!nzchar(message) && length(conflict_fields)) {
    message <- paste0("Candidate conflicts with user identifier: ", paste(conflict_fields, collapse = ", "), ".")
  }
  list(message = message, conflict_fields = unname(conflict_fields), comparison = comparison)
}

get_standard_review <- function(project_root, batch_id, import_row_id = NULL) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_review_batch(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  overview <- db_review_overview(conn, batch$id[[1L]])
  rows <- overview$rows
  validation_issues <- decorate_standard_validation_issues(
    db_get_standard_validation_issues(conn, batch$id[[1L]])
  )
  review_issues <- validation_issues[
    validation_issues$routed_to == "review" &
      validation_issues$issue_code != "salt_or_solvate_name",
    ,
    drop = FALSE
  ]
  issue_counts <- table(review_issues$import_row_id)
  rows$review_issue_count <- as.integer(issue_counts[rows$import_row_id])
  rows$review_issue_count[is.na(rows$review_issue_count)] <- 0L
  included <- rows[rows$validation_disposition == "included", , drop = FALSE]
  high_confidence <- review_high_confidence_threshold()
  bulk_ready <- review_bulk_acceptance_ready(included, high_confidence)
  result <- list(
    batch = batch[1L, , drop = FALSE], rows = rows,
    summary = list(
      total = nrow(included),
      auto_resolved = sum(bulk_ready, na.rm = TRUE),
      needs_review = sum(included$review_status %in% c("pending", "needs_review")),
      duplicate_candidates = sum(included$duplicate_count > 0L),
      conflicts = sum(included$resolution_status == "conflict"),
      not_found = sum(included$resolution_status == "not_found"),
      ready = sum(included$review_status %in% c("approved", "rejected") & !is.na(included$final_action))
    )
  )
  if (!is.null(import_row_id)) {
    row <- db_get_review_row(conn, batch$id[[1L]], import_row_id)
    if (nrow(row) != 1L) stop("Cannot find the staging record.", call. = FALSE)
    overview_row <- rows[rows$import_row_id == import_row_id, , drop = FALSE]
    row$matched_compound_id <- if (nrow(overview_row)) overview_row$matched_compound_id[[1L]] else NA_character_
    row$matched_standard_id <- if (nrow(overview_row)) overview_row$matched_standard_id[[1L]] else NA_character_
    result$selected_row <- row[1L, , drop = FALSE]
    result$candidates <- db_get_review_candidates(conn, row$id[[1L]])
    result$fields <- review_field_comparison(conn, row)
    result$duplicates <- db_get_duplicate_matches(conn, row$id[[1L]])
    result$review_issues <- review_issues[review_issues$import_row_id == import_row_id, , drop = FALSE]
    result$audit <- db_review_audit(conn, import_row_id)
  }
  result
}

review_high_confidence_threshold <- function() 0.80

review_identity_name_consistent <- function(input_name, resolved_name, max_distance = 0.20) {
  normalize <- function(x) {
    value <- as.character(x)
    value[is.na(value)] <- ""
    gsub("[^a-z0-9]+", "", tolower(value), perl = TRUE)
  }
  input_key <- normalize(input_name)
  resolved_key <- normalize(resolved_name)
  mapply(function(input_value, resolved_value) {
    if (!nzchar(input_value) || !nzchar(resolved_value)) return(FALSE)
    if (identical(input_value, resolved_value) || grepl(input_value, resolved_value, fixed = TRUE) ||
        grepl(resolved_value, input_value, fixed = TRUE)) return(TRUE)
    distance <- utils::adist(input_value, resolved_value)[[1L]] / max(nchar(input_value), nchar(resolved_value))
    is.finite(distance) && distance <= max_distance
  }, input_key, resolved_key, USE.NAMES = FALSE)
}

review_bulk_acceptance_ready <- function(rows, threshold = review_high_confidence_threshold()) {
  if (!nrow(rows)) return(logical())
  input_formula <- trimws(as.character(rows$input_molecular_formula))
  candidate_formula <- trimws(as.character(rows$molecular_formula))
  input_missing <- is.na(input_formula) | !nzchar(input_formula)
  formula_consistent <- input_missing | (
    !is.na(candidate_formula) & nzchar(candidate_formula) &
      toupper(input_formula) == toupper(candidate_formula)
  )
  unique_safe <- rows$validation_disposition == "included" &
    rows$review_status %in% c("pending", "needs_review") &
    rows$resolution_status == "resolved" &
    rows$candidate_count == 1L & rows$duplicate_count == 0L &
    rows$review_issue_count == 0L & formula_consistent
  confidence <- suppressWarnings(as.numeric(rows$identity_confidence))
  high_confidence <- unique_safe & !is.na(confidence) & confidence >= threshold
  provider <- if ("provider" %in% names(rows)) as.character(rows$provider) else rep(NA_character_, nrow(rows))
  manual_only <- unique_safe & !is.na(provider) & provider == "manual"
  high_confidence | manual_only
}

bulk_accept_high_confidence_review <- function(project_root, batch_id, reviewer = "user") {
  review <- get_standard_review(project_root, batch_id)
  threshold <- review_high_confidence_threshold()
  candidates <- review$rows[review_bulk_acceptance_ready(review$rows, threshold), , drop = FALSE]
  accepted <- 0L
  for (import_row_id in candidates$import_row_id) {
    set_standard_review_decision(project_root, batch_id, import_row_id, "add_new", reviewer, "Batch-accept high-confidence unique candidates")
    accepted <- accepted + 1L
  }
  list(accepted = accepted, review = get_standard_review(project_root, batch_id))
}
