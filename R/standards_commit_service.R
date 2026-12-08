empty_commit_issues <- function() {
  data.frame(
    scope = character(), import_row_id = character(), row_number = integer(),
    code = character(), message = character(), stringsAsFactors = FALSE
  )
}

add_commit_issue <- function(issues, scope, code, message, row = NULL) {
  entry <- data.frame(
    scope = scope,
    import_row_id = if (is.null(row)) NA_character_ else row$import_row_id[[1L]],
    row_number = if (is.null(row)) NA_integer_ else row$row_number[[1L]],
    code = code,
    message = message,
    stringsAsFactors = FALSE
  )
  rbind(issues, entry)
}

commit_compound_identity_key <- function(fields) {
  inchikey <- toupper(review_value(fields$inchikey))
  if (!is.na(inchikey)) return(paste0("inchikey:", inchikey))
  cid <- review_value(fields$pubchem_cid)
  if (!is.na(cid)) return(paste0("pubchem:", cid))
  smiles <- normalized_review_structure(fields$canonical_smiles)
  if (!is.na(smiles)) return(paste0("smiles:", smiles))
  NULL
}

merge_commit_compound_fields <- function(existing, incoming) {
  if (is.null(existing)) return(incoming)
  for (field in review_compound_fields()) {
    if (is.null(trim_to_null(existing[[field]])) && !is.null(trim_to_null(incoming[[field]]))) {
      existing[[field]] <- incoming[[field]]
    }
  }
  existing
}

method_commit_issues <- function(conn) {
  issues <- empty_commit_issues()
  method <- db_get_active_method(conn)
  required_method_fields <- c(
    column_name = "Column name/model",
    mobile_phase_a = "Mobile phase A",
    mobile_phase_b = "Mobile phase B",
    runtime_min = "Total runtime"
  )
  for (field in names(required_method_fields)) {
    if (is.null(trim_to_null(method[[field]][[1L]]))) {
      issues <- add_commit_issue(
        issues, "method", paste0("missing_", field),
        paste0("Required before the first commit: ", required_method_fields[[field]], ".")
      )
    }
  }

  modes <- db_get_acquisition_modes(conn, method$id[[1L]])
  if (!length(modes)) {
    issues <- add_commit_issue(issues, "method", "missing_ion_mode", "At least one acquisition mode must be enabled before the first commit.")
  }
  lc_methods <- db_get_lc_methods(conn, method$id[[1L]])
  for (mode in modes) {
    lc <- lc_methods[[mode]]
    label <- if (mode == "positive") "positive" else "negative"
    for (field in names(required_method_fields)) {
      value <- if (is.null(lc) || !nrow(lc)) NULL else trim_to_null(lc[[field]][[1L]])
      if (is.null(value)) {
        issues <- add_commit_issue(
          issues, "method", paste0("missing_", mode, "_", field),
          paste0("The ", label, " mode requires ", required_method_fields[[field]], ".")
        )
      }
    }
  }
  methods <- db_get_ms_methods(conn, method$id[[1L]])
  for (mode in modes) {
    ms <- methods[[mode]]
    label <- if (mode == "positive") "positive" else "negative"
    if (is.null(ms) || !nrow(ms)) {
      issues <- add_commit_issue(issues, "method", paste0("missing_ms_method_", mode), paste0("The ", label, " mode is missing an MS method."))
      next
    }
    checks <- c(instrument_model = "Instrument model", acquisition_type = "Acquisition type", ms1_min_mz = "MS1 min m/z", ms1_max_mz = "MS1 max m/z")
    for (field in names(checks)) {
      if (is.null(trim_to_null(ms[[field]][[1L]]))) {
        issues <- add_commit_issue(
          issues, "method", paste0("missing_", mode, "_", field),
          paste0("The ", label, " mode requires ", checks[[field]], ".")
        )
      }
    }
  }
  issues
}

commit_action_summary <- function(rows) {
  included <- rows[rows$validation_disposition == "included", , drop = FALSE]
  count_action <- function(action) sum(included$final_action == action, na.rm = TRUE)
  list(
    new_compounds = count_action("add_new"),
    new_standards = 0L,
    updated_standards = 0L,
    new_solutions = 0L,
    skipped = count_action("skip"),
    rejected = count_action("reject"),
    excluded = sum(rows$validation_disposition == "excluded")
  )
}

commit_preflight_conn <- function(conn, batch_id) {
  batch <- db_commit_batch(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  rows <- db_commit_rows(conn, batch$id[[1L]])
  included <- rows[rows$validation_disposition == "included", , drop = FALSE]
  issues <- empty_commit_issues()
  warnings <- empty_commit_issues()

  if (batch$status[[1L]] == "committed") {
    issues <- add_commit_issue(issues, "batch", "already_committed", "This batch is already committed and cannot be submitted again.")
  } else if (!identical(batch$status[[1L]], "review")) {
    issues <- add_commit_issue(issues, "batch", "invalid_batch_status", "Only batches that have finished Enrich and entered Review can be committed.")
  }
  if (!nrow(included)) issues <- add_commit_issue(issues, "batch", "no_included_rows", "This batch has no included records.")
  if (any(included$review_status %in% c("pending", "needs_review") | is.na(included$final_action))) {
    pending <- included[included$review_status %in% c("pending", "needs_review") | is.na(included$final_action), , drop = FALSE]
    for (i in seq_len(nrow(pending))) {
      issues <- add_commit_issue(issues, "row", "review_not_terminal", "This record has no saved final review decision yet.", pending[i, , drop = FALSE])
    }
  }

  commit_fields <- list()
  new_compound_groups <- list()
  for (i in seq_len(nrow(included))) {
    row <- included[i, , drop = FALSE]
    action <- row$final_action[[1L]]
    if (is.na(action) || action %in% c("skip", "reject")) next
    if (!identical(action, "add_new")) {
      issues <- add_commit_issue(
        issues, "row", "unsupported_import_action",
        "Commit currently only adds new compounds; it no longer links existing compounds or updates standards.",
        row
      )
      next
    }
    fields <- review_final_values_as_list(conn, row$id[[1L]])
    commit_fields[[row$import_row_id[[1L]]]] <- fields
    if (is.na(row$selected_candidate_fk[[1L]])) {
      issues <- add_commit_issue(issues, "row", "candidate_not_selected", "Select or create a Candidate before adding or updating committed records.", row)
    }
    if (is.null(trim_to_null(fields$preferred_name))) {
      issues <- add_commit_issue(issues, "row", "missing_preferred_name", "Final preferred_name cannot be empty.", row)
    }
    has_formula <- !is.null(trim_to_null(fields$molecular_formula))
    has_mass <- !is.null(trim_to_null(fields$monoisotopic_mass)) ||
      !is.null(trim_to_null(row$exact_mass[[1L]]))
    if (!has_formula && !has_mass) {
      warnings <- add_commit_issue(warnings, "row", "incomplete_ion_target_metadata", "Both formula and monoisotopic mass are missing; you may commit, but complete Ion Targets cannot be generated directly later.", row)
    }
    matches <- db_get_duplicate_matches(conn, row$id[[1L]])
    existing_reference <- is_reference_standard_type(row$metabolite_type[[1L]]) &&
      nrow(db_find_compound_by_preferred_name(conn, fields$preferred_name %||% row$name[[1L]]))
    if (review_strong_compound_duplicate(matches) && !existing_reference) {
      issues <- add_commit_issue(issues, "row", "strong_compound_duplicate", "Strong Compound duplicate evidence blocks submitting as Add new.", row)
    }
    compound_key <- commit_compound_identity_key(fields) %||% paste0("row:", row$import_row_id[[1L]])
    new_compound_groups[[compound_key]] <- c(
      new_compound_groups[[compound_key]] %||% character(), row$import_row_id[[1L]]
    )
  }
  shared_compound_groups <- new_compound_groups[lengths(new_compound_groups) > 1L]
  for (compound_key in names(shared_compound_groups)) {
    ids <- shared_compound_groups[[compound_key]]
    conflicting_fields <- review_compound_fields()[vapply(review_compound_fields(), function(field) {
      values <- vapply(ids, function(id) review_value(commit_fields[[id]][[field]]), character(1L))
      length(unique(values[!is.na(values)])) > 1L
    }, logical(1L))]
    if (!length(conflicting_fields)) next
    for (id in ids) {
      row <- included[included$import_row_id == id, , drop = FALSE]
      issues <- add_commit_issue(
        issues, "row", "within_batch_compound_metadata_conflict",
        paste0(
          "Several rows in this batch will reuse the same new Compound, but final fields conflict: ",
          paste(conflicting_fields, collapse = ", "), ". Unify the final values before submitting."
        ),
        row
      )
    }
  }

  project <- db_get_project(conn)
  writes_compounds <- any(included$final_action == "add_new", na.rm = TRUE)
  method_locked <- isTRUE(as.logical(project$method_locked[[1L]]))
  requires_lock_confirmation <- !method_locked && writes_compounds
  if (requires_lock_confirmation) issues <- rbind(issues, method_commit_issues(conn))
  summary <- commit_action_summary(rows)
  list(
    batch = batch[1L, , drop = FALSE], rows = rows, issues = issues, warnings = warnings,
    summary = summary, eligible = !nrow(issues), method_locked = method_locked,
    requires_lock_confirmation = requires_lock_confirmation,
    results = if (batch$status[[1L]] == "committed") db_commit_results(conn, batch$id[[1L]]) else data.frame()
  )
}

get_standard_commit <- function(project_root, batch_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  commit_preflight_conn(conn, batch_id)
}

format_commit_blockers <- function(issues) {
  if (!nrow(issues)) return("")
  paste(unique(ifelse(
    is.na(issues$import_row_id), issues$message,
    paste0(issues$import_row_id, ": ", issues$message)
  )), collapse = " ")
}

commit_standard_import_batch <- function(project_root, batch_id, confirm_method_lock = FALSE,
                                         actor = "user") {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  result <- DBI::dbWithTransaction(conn, {
    batch <- db_commit_batch(conn, batch_id)
    if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
    rows <- db_commit_rows(conn, batch$id[[1L]])
    included <- rows[rows$validation_disposition == "included", , drop = FALSE]
    for (i in seq_len(nrow(included))) {
      if (included$final_action[[i]] %in% c("skip", "reject") || is.na(included$final_action[[i]])) next
      run_standard_duplicate_check_conn(conn, included[i, , drop = FALSE], now, preserve_decisions = TRUE)
    }
    preflight <- commit_preflight_conn(conn, batch_id)
    if (!preflight$eligible) stop(format_commit_blockers(preflight$issues), call. = FALSE)
    if (preflight$requires_lock_confirmation && !isTRUE(confirm_method_lock)) {
      stop("The first commit permanently locks critical LC–MS method fields; you must confirm explicitly before submitting.", call. = FALSE)
    }
    DBI::dbExecute(
      conn, "UPDATE import_batches SET commit_started_at = COALESCE(commit_started_at, ?), updated_at = ? WHERE id = ?",
      params = list(now, now, batch$id[[1L]])
    )

    rows <- db_commit_rows(conn, batch$id[[1L]])
    included <- rows[rows$validation_disposition == "included", , drop = FALSE]
    compound_map <- list()
    compound_field_map <- list()
    compound_confidence_map <- list()
    add_rows <- included[included$final_action == "add_new", , drop = FALSE]
    if (nrow(add_rows)) {
      for (i in seq_len(nrow(add_rows))) {
        fields <- review_final_values_as_list(conn, add_rows$id[[i]])
        identity_key <- commit_compound_identity_key(fields) %||% paste0("row:", add_rows$import_row_id[[i]])
        compound_field_map[[identity_key]] <- merge_commit_compound_fields(
          compound_field_map[[identity_key]], fields
        )
        confidence <- add_rows$identity_confidence[[i]]
        current_confidence <- compound_confidence_map[[identity_key]]
        if (!is.na(confidence) && (is.null(current_confidence) || is.na(current_confidence) || confidence > current_confidence)) {
          compound_confidence_map[[identity_key]] <- confidence
        }
      }
    }
    summary <- list(new_compounds = 0L, new_standards = 0L, updated_standards = 0L,
                    new_solutions = 0L, skipped = 0L, rejected = 0L,
                    excluded = sum(rows$validation_disposition == "excluded"))
    purchase_field_map <- c(
      supplier = "supplier", purity_value = "purity_value", purity_unit = "purity_unit",
      standard_storage_condition = "standard_storage_condition", solution_name = "solution_name",
      concentration_value = "concentration_value", concentration_unit = "concentration_unit",
      solvent = "solvent", preparation_date = "preparation_date",
      solution_storage_condition = "solution_storage_condition", notes = "notes"
    )

    for (i in seq_len(nrow(included))) {
      row <- included[i, , drop = FALSE]
      action <- row$final_action[[1L]]
      compound <- NULL
      if (action == "skip") {
        summary$skipped <- summary$skipped + 1L
      } else if (action == "reject") {
        summary$rejected <- summary$rejected + 1L
      } else if (action == "add_new") {
        fields <- review_final_values_as_list(conn, row$id[[1L]])
        identity_key <- commit_compound_identity_key(fields) %||% paste0("row:", row$import_row_id[[1L]])
        compound <- compound_map[[identity_key]]
        if (is.null(compound) && is_reference_standard_type(row$metabolite_type[[1L]])) {
          existing <- db_find_compound_by_preferred_name(
            conn, fields$preferred_name %||% row$name[[1L]]
          )
          if (nrow(existing)) {
            compound <- list(id = existing$id[[1L]], compound_id = existing$compound_id[[1L]])
            db_update_compound_metabolite_type(
              conn, compound$id, canonical_metabolite_type(row$metabolite_type[[1L]]), now
            )
            compound_map[[identity_key]] <- compound
          }
        }
        if (is.null(compound)) {
          compound <- db_insert_commit_compound(
            conn, compound_field_map[[identity_key]],
            compound_confidence_map[[identity_key]] %||% row$identity_confidence[[1L]],
            row, now
          )
          compound_map[[identity_key]] <- compound
          summary$new_compounds <- summary$new_compounds + 1L
          db_commit_input_provenance(
            conn, batch$id[[1L]], row, "compound", compound$compound_id, purchase_field_map, actor, now
          )
        }
        commit_imported_reference_rt(conn, compound$id, row, now)
        db_commit_compound_provenance(conn, batch$id[[1L]], row$id[[1L]], compound$compound_id, actor, now)
      } else {
        stop("Commit currently only adds new compounds; it no longer links existing compounds or updates standards.", call. = FALSE)
      }
      db_set_commit_row_result(conn, row$id[[1L]], compound$id %||% NULL, NULL, NULL, now)
      db_insert_audit(
        conn, "standard_import_row_committed", "standard_import_row", row$import_row_id[[1L]],
        list(action = action, compound_id = compound$compound_id %||% NULL), actor
      )
    }
    db_finish_commit_batch(conn, batch$id[[1L]], summary, actor, now)
    db_insert_audit(conn, "standards_batch_committed", "import_batch", batch_id, summary, actor)
    list(summary = summary, batch_fk = batch$id[[1L]])
  })
  committed <- get_standard_commit(project_root, batch_id)
  committed$transaction_summary <- result$summary
  committed$project <- project_snapshot(project_root)
  committed
}
