enrichment_transport <- function(transports, provider) {
  if (is.null(transports)) return(NULL)
  if (is.function(transports)) return(transports)
  transports[[provider]] %||% NULL
}

first_present_row_value <- function(row, fields) {
  for (field in fields) {
    value <- row[[field]][[1L]]
    if (!is_blank_upload_value(value)) return(list(type = field, value = trimws(as.character(value))))
  }
  NULL
}

standard_row_query <- function(row) {
  plan <- standard_row_query_plan(row)
  if (length(plan)) plan[[1L]] else NULL
}

standard_row_query_plan <- function(row) {
  plan <- list()
  add <- function(type, value) {
    if (!is_blank_upload_value(value)) plan[[length(plan) + 1L]] <<- list(type = type, value = trimws(as.character(value)))
  }
  add("inchikey", row$inchikey[[1L]])
  add("pubchem_cid", row$pubchem_cid[[1L]])
  add("smiles", row$smiles[[1L]])
  add("cas_id", row$cas_id[[1L]])
  add("name", row$name[[1L]])
  synonyms <- trim_to_null(row$synonym[[1L]])
  if (!is.null(synonyms)) {
    for (value in trimws(strsplit(synonyms, ";", fixed = TRUE)[[1L]])) add("synonym", value)
  }
  plan
}

candidate_identifier_conflicts <- function(candidate, row) {
  comparisons <- list(
    pubchem_cid = c(trim_to_null(row$pubchem_cid), trim_to_null(candidate$pubchem_cid)),
    inchikey = c(toupper(trim_to_null(row$inchikey) %||% ""), toupper(trim_to_null(candidate$inchikey) %||% "")),
    molecular_formula = c(trim_to_null(row$molecular_formula), trim_to_null(candidate$molecular_formula))
  )
  conflicts <- character()
  for (field in names(comparisons)) {
    pair <- comparisons[[field]]
    if (length(pair) == 2L && all(nzchar(pair)) && !identical(pair[[1L]], pair[[2L]])) conflicts <- c(conflicts, field)
  }
  conflicts
}

candidate_name_matches <- function(row, candidate) {
  input_name <- tolower(trim_to_null(row$name) %||% "")
  if (!nzchar(input_name)) return(FALSE)
  names <- c(candidate$preferred_name, strsplit(candidate$synonym %||% "", ";", fixed = TRUE)[[1L]])
  any(tolower(trimws(names)) == input_name, na.rm = TRUE)
}

adjust_candidate_confidence <- function(candidate, row, query_type, candidate_count) {
  confidence <- as.numeric(candidate$confidence %||% 0)
  if (identical(query_type, "cas_id") && candidate_count == 1L && candidate_name_matches(row, candidate)) {
    confidence <- max(confidence, 0.95)
  }
  if (candidate_count > 1L) confidence <- min(confidence, 0.60)
  candidate$confidence <- confidence
  candidate
}

candidate_numeric_mass <- function(candidate) {
  value <- suppressWarnings(as.numeric(candidate$monoisotopic_mass %||% NA_real_))
  if (is.finite(value) && value > 0) value else NA_real_
}

row_uploaded_mass <- function(row) {
  raw <- trim_to_null(row$exact_mass[[1L]])
  if (is.null(raw)) return(NA_real_)
  value <- suppressWarnings(as.numeric(raw))
  if (is.finite(value) && value > 0) value else NA_real_
}

row_has_formula_or_mass <- function(row) {
  !is.null(trim_to_null(row$molecular_formula[[1L]])) || is.finite(row_uploaded_mass(row))
}

candidate_formula_or_mass_mismatch <- function(candidate, row) {
  uploaded_formula <- trim_to_null(row$molecular_formula[[1L]])
  candidate_formula <- trim_to_null(candidate$molecular_formula)
  if (!is.null(uploaded_formula) && !is.null(candidate_formula) &&
      !identical(uploaded_formula, candidate_formula)) {
    return(TRUE)
  }
  uploaded_mass <- row_uploaded_mass(row)
  candidate_mass <- candidate_numeric_mass(candidate)
  if (is.finite(uploaded_mass) && is.finite(candidate_mass)) {
    ppm <- abs(candidate_mass - uploaded_mass) / uploaded_mass * 1e6
    if (ppm > 20 && abs(candidate_mass - uploaded_mass) > 0.02) return(TRUE)
  }
  FALSE
}

filter_candidates_by_uploaded_formula_or_mass <- function(candidates, row) {
  if (!length(candidates) || !row_has_formula_or_mass(row)) return(candidates)
  keep <- !vapply(candidates, candidate_formula_or_mass_mismatch, logical(1L), row = row)
  candidates[keep]
}

enrichment_http_failed <- function(result) {
  response <- result$lookup_response
  !is.null(response) && (is.na(response$status_code) || response$status_code == 0L || response$status_code >= 500L)
}

resolve_standard_row <- function(project_root, conn, row, refresh = FALSE, transports = NULL,
                                 classify = TRUE) {
  query <- standard_row_query(row)
  query_plan <- standard_row_query_plan(row)
  if (is.null(query)) {
    return(list(status = "not_found", query_type = NA_character_, query_value = NA_character_,
                provider = NA_character_, candidates = list(), message = "No identifier is available for lookup."))
  }

  candidates <- list()
  provider <- "pubchem"
  failed <- FALSE
  for (attempt in query_plan) {
    resolved <- pubchem_resolve(
      project_root, conn, attempt$type, attempt$value, refresh = refresh,
      transport = enrichment_transport(transports, "pubchem")
    )
    failed <- failed || enrichment_http_failed(resolved)
    if (length(resolved$candidates)) {
      kept <- filter_candidates_by_uploaded_formula_or_mass(resolved$candidates, row)
      if (length(kept)) {
        candidates <- kept
        query <- attempt
        break
      }
    }
  }

  fallback_plan <- query_plan[vapply(query_plan, function(x) x$type %in% c("cas_id", "name", "synonym"), logical(1L))]
  if (!length(candidates) && length(fallback_plan)) {
    for (attempt in fallback_plan) {
      cir <- cir_resolve(
        project_root, conn, attempt$type, attempt$value, refresh = refresh,
        transport = enrichment_transport(transports, "cir")
      )
      if (!cir$found) next
      query <- attempt
      if (!is.na(cir$inchikey)) {
        retried <- pubchem_resolve(
          project_root, conn, "inchikey", cir$inchikey, refresh = refresh,
          transport = enrichment_transport(transports, "pubchem"),
          evidence = list(cir_fallback = TRUE, original_query_type = attempt$type, original_query_value = attempt$value)
        )
        candidates <- lapply(retried$candidates, function(candidate) {
          candidate$confidence <- min(candidate$confidence, 0.72)
          candidate
        })
        failed <- failed && enrichment_http_failed(retried)
      }
      if (!length(candidates)) candidates <- list(cir_candidate(cir, row$name[[1L]]))
      candidates <- filter_candidates_by_uploaded_formula_or_mass(candidates, row)
      if (length(candidates)) {
        provider <- if (all(vapply(candidates, function(x) x$provider == "cir", logical(1L)))) "cir" else "pubchem+cir"
        break
      }
    }
  }

  candidates <- filter_candidates_by_uploaded_formula_or_mass(candidates, row)
  candidates <- lapply(candidates, adjust_candidate_confidence, row = row, query_type = query$type, candidate_count = length(candidates))
  if (!length(candidates)) {
    return(list(
      status = if (failed) "failed" else "not_found", query_type = query$type, query_value = query$value,
      provider = provider, candidates = list(),
      message = if (failed) "External service request failed; retry later." else "Neither PubChem nor CIR found a candidate."
    ))
  }

  conflicts <- unique(unlist(lapply(candidates, candidate_identifier_conflicts, row = row), use.names = FALSE))
  status <- if (length(conflicts)) {
    "conflict"
  } else if (length(candidates) > 1L || candidates[[1L]]$confidence < 0.80) {
    "ambiguous"
  } else {
    "resolved"
  }
  selected_index <- if (identical(status, "resolved")) 1L else integer()

  if (length(selected_index) && isTRUE(classify)) {
    candidate <- candidates[[selected_index]]
    if (candidate$classification_status != "complete" && !is.na(candidate$inchikey) && nzchar(candidate$inchikey)) {
      classification <- classyfire_lookup(
        project_root, conn, candidate$inchikey, refresh = refresh,
        transport = enrichment_transport(transports, "classyfire")
      )
      candidate[names(classification)] <- classification
      candidate$classification_status <- classification$status
      candidate$classification_error <- classification$error
      candidate$classyfire_cache_entry_fk <- classification$cache_entry_id
      candidates[[selected_index]] <- candidate
    } else if (is.na(candidate$inchikey) || !nzchar(candidate$inchikey)) {
      candidate$classification_status <- "not_available"
      candidates[[selected_index]] <- candidate
    }
  }

  message <- switch(
    status,
    resolved = if (length(selected_index)) "The unique candidate above the auto-select threshold is selected; user input is kept and field sources can be reviewed later." else "A unique candidate was found, but confidence is below the auto-select threshold; confirm it in Review.",
    ambiguous = if (length(candidates) > 1L) paste0("Found ", length(candidates), " candidates; the first hit was not auto-selected.") else "A unique candidate was found, but confidence is below the auto-select threshold; confirm it in Review.",
    conflict = paste0("Candidate conflicts with user identifier: ", paste(conflicts, collapse = ", "), "."),
    ""
  )
  list(
    status = status, query_type = query$type, query_value = query$value, provider = provider,
    candidates = candidates, selected_index = selected_index, conflicts = conflicts, message = message
  )
}

persist_standard_row_enrichment <- function(conn, batch_fk, row, result, now) {
  db_clear_row_enrichment(conn, row$id[[1L]])
  inserted <- vector("list", length(result$candidates))
  for (i in seq_along(result$candidates)) {
    inserted[[i]] <- db_insert_compound_candidate(conn, row$id[[1L]], result$candidates[[i]], now)
  }
  selected_fk <- NA_integer_
  selected_candidate <- NULL
  if (length(result$selected_index)) {
    selected_fk <- inserted[[result$selected_index]]$id
    selected_candidate <- result$candidates[[result$selected_index]]
    db_select_compound_candidate(conn, row$id[[1L]], selected_fk, now)
    db_insert_suggested_provenance(conn, batch_fk, row$id[[1L]], selected_candidate, row, now)
  }
  classification_status <- if (is.null(selected_candidate)) {
    if (result$status %in% c("ambiguous", "conflict")) "pending" else "not_required"
  } else {
    selected_candidate$classification_status %||% "pending"
  }
  db_finish_enrichment_row(conn, row$id[[1L]], list(
    enrichment_status = if (identical(result$status, "failed")) "failed" else "complete",
    resolution_status = if (identical(result$status, "failed")) "not_found" else result$status,
    query_type = result$query_type, query_value = result$query_value, provider = result$provider,
    message = result$message, classification_status = classification_status,
    selected_candidate_fk = selected_fk,
    identity_confidence = if (length(result$candidates)) max(vapply(result$candidates, function(x) x$confidence %||% 0, numeric(1L))) else NA_real_
  ), now)
}

enrichment_eligibility <- function(project_root, batch_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_standard_import_batch_record(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  rows <- db_get_standard_import_rows(conn, batch$id[[1L]])
  included <- rows$validation_disposition == "included"
  errors <- db_enrichment_blocking_error_count(conn, batch$id[[1L]])
  reasons <- character()
  if (batch$status[[1L]] %in% c("committed", "cancelled")) reasons <- c(reasons, "A submitted or cancelled batch cannot be enriched.")
  if (is.na(batch$validated_at[[1L]]) || !nzchar(batch$validated_at[[1L]] %||% "")) reasons <- c(reasons, "Validate must be run first.")
  if (!sum(included)) reasons <- c(reasons, "No included staging records.")
  if (errors > 0L) reasons <- c(reasons, paste0("Still ", errors, " Errors."))
  list(eligible = !length(reasons), reasons = reasons, included = sum(included), errors = errors, batch = batch)
}

enrich_standard_import_batch <- function(project_root, batch_id, retry = c("pending", "failed", "all"),
                                         refresh = FALSE, transports = NULL, progress = NULL) {
  retry <- match.arg(retry)
  eligibility <- enrichment_eligibility(project_root, batch_id)
  if (!eligibility$eligible) stop(paste(eligibility$reasons, collapse = " "), call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch_fk <- eligibility$batch$id[[1L]]
  rows <- db_rows_for_enrichment(conn, batch_fk, retry = if (retry == "failed") "failed" else "all")
  if (retry == "pending") rows <- rows[rows$enrichment_status != "complete", , drop = FALSE]
  if (!nrow(rows)) return(get_standard_enrichment(project_root, batch_id))

  now <- utc_now()
  db_prepare_enrichment_batch(conn, batch_fk, rows$id, now)
  db_start_enrichment_progress(conn, batch_fk, "identity", nrow(rows), now)
  succeeded <- FALSE
  on.exit({
    if (!succeeded) {
      try(db_set_standard_batch_status(conn, batch_fk, "failed"), silent = TRUE)
      try(db_finish_enrichment_progress(conn, batch_fk, "failed", "The enrichment task stopped unexpectedly; inspect the error and retry."), silent = TRUE)
    }
  }, add = TRUE)
  for (i in seq_len(nrow(rows))) {
    row <- rows[i, , drop = FALSE]
    db_update_enrichment_progress(
      conn, batch_fk, i - 1L, row$import_row_id[[1L]], row$name[[1L]],
      paste0("Querying Row ", row$row_number[[1L]], " · ", row$name[[1L]])
    )
    if (is.function(progress)) progress(i, nrow(rows), row)
    result <- tryCatch(
      resolve_standard_row(project_root, conn, row, refresh = refresh, transports = transports),
      error = function(e) list(
        status = "failed", query_type = standard_row_query(row)$type %||% NA_character_,
        query_value = standard_row_query(row)$value %||% NA_character_, provider = NA_character_,
        candidates = list(), selected_index = integer(), message = conditionMessage(e)
      )
    )
    DBI::dbWithTransaction(conn, persist_standard_row_enrichment(conn, batch_fk, row, result, utc_now()))
    db_update_enrichment_progress(
      conn, batch_fk, i, row$import_row_id[[1L]], row$name[[1L]],
      paste0("Completed ", i, " / ", nrow(rows), ": ", row$name[[1L]])
    )
  }
  db_finish_enrichment_batch(conn, batch_fk, utc_now())
  db_finish_enrichment_progress(conn, batch_fk, "complete", paste0("Enrichment finished: ", nrow(rows), " / ", nrow(rows), "."))
  db_insert_audit(conn, "standards_batch_enriched", "import_batch", batch_id, list(rows = nrow(rows), retry = retry, refresh = refresh))
  succeeded <- TRUE
  get_standard_enrichment(project_root, batch_id)
}

retry_standard_classification <- function(project_root, batch_id, refresh = TRUE, transports = NULL) {
  eligibility <- enrichment_eligibility(project_root, batch_id)
  if (!eligibility$eligible) stop(paste(eligibility$reasons, collapse = " "), call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch_fk <- eligibility$batch$id[[1L]]
  rows <- db_rows_for_enrichment(conn, batch_fk, retry = "classyfire")
  db_start_enrichment_progress(conn, batch_fk, "classyfire", nrow(rows), utc_now())
  succeeded <- FALSE
  on.exit({
    if (!succeeded) {
      try(db_finish_enrichment_progress(conn, batch_fk, "failed", "ClassyFire retry stopped unexpectedly; try again later."), silent = TRUE)
    }
  }, add = TRUE)
  for (i in seq_len(nrow(rows))) {
    db_update_enrichment_progress(
      conn, batch_fk, i - 1L, rows$import_row_id[[i]], rows$name[[i]],
      paste0("Classifying Row ", rows$row_number[[i]], " · ", rows$name[[i]])
    )
    candidates <- DBI::dbGetQuery(
      conn,
      "SELECT cc.* FROM compound_candidates cc JOIN standard_import_rows sir ON sir.selected_candidate_fk = cc.id WHERE sir.id = ?",
      params = list(rows$id[[i]])
    )
    if (!nrow(candidates) || is.na(candidates$inchikey[[1L]])) next
    result <- classyfire_lookup(
      project_root, conn, candidates$inchikey[[1L]], refresh = refresh,
      transport = enrichment_transport(transports, "classyfire")
    )
    now <- utc_now()
    DBI::dbWithTransaction(conn, {
      db_update_candidate_classification(conn, candidates$id[[1L]], result, now)
      DBI::dbExecute(
        conn,
        "UPDATE standard_import_rows SET classification_status = ?, updated_at = ? WHERE id = ?",
        params = list(result$status, now, rows$id[[i]])
      )
      updated <- DBI::dbGetQuery(conn, "SELECT * FROM compound_candidates WHERE id = ?", params = list(candidates$id[[1L]]))
      db_insert_suggested_provenance(conn, batch_fk, rows$id[[i]], as.list(updated[1L, , drop = FALSE]), rows[i, , drop = FALSE], now)
    })
    db_update_enrichment_progress(
      conn, batch_fk, i, rows$import_row_id[[i]], rows$name[[i]],
      paste0("Finished classifying ", i, " / ", nrow(rows), ": ", rows$name[[i]])
    )
  }
  db_finish_enrichment_progress(conn, batch_fk, "complete", paste0("ClassyFire retry finished: ", nrow(rows), " / ", nrow(rows), "."))
  succeeded <- TRUE
  get_standard_enrichment(project_root, batch_id)
}

get_standard_enrichment_progress <- function(project_root, batch_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_standard_import_batch_record(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  db_get_enrichment_progress(conn, batch$id[[1L]])
}

get_standard_enrichment <- function(project_root, batch_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_standard_import_batch_record(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  result <- db_enrichment_overview(conn, batch$id[[1L]])
  included <- result$rows$validation_disposition == "included"
  rows <- result$rows[included, , drop = FALSE]
  result$batch <- batch[1L, , drop = FALSE]
  result$progress <- db_get_enrichment_progress(conn, batch$id[[1L]])
  result$summary <- list(
    total = nrow(rows),
    complete = sum(rows$resolution_status == "resolved" & rows$enrichment_status == "complete"),
    ambiguous = sum(rows$resolution_status == "ambiguous"),
    conflicts = sum(rows$resolution_status == "conflict"),
    not_found = sum(rows$resolution_status == "not_found" & rows$enrichment_status != "failed"),
    failed = sum(rows$enrichment_status == "failed"),
    classification_pending = sum(rows$classification_status == "pending"),
    classification_failed = sum(rows$classification_status == "failed")
  )
  result
}
