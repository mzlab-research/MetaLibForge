eic_restore_table_state <- function(compounds, saved_start = 0L, saved_id = NULL, page_length = 12L,
                                    saved_search = NULL, saved_columns = NULL) {
  n <- if (is.null(compounds)) 0L else nrow(compounds)
  page_length <- as.integer(page_length)[[1L]]
  saved_start <- as.integer(saved_start)[[1L]]
  if (!is.finite(page_length) || page_length < 1L) page_length <- 12L
  if (!is.finite(saved_start) || saved_start < 0L) saved_start <- 0L
  search <- as.character(saved_search %||% "")[[1L]]
  if (is.na(search)) search <- ""
  columns <- saved_columns
  if (!n) return(list(start = 0L, selected = integer(), search = search, columns = columns))
  max_start <- ((n - 1L) %/% page_length) * page_length
  start <- min(saved_start, max_start)
  selected <- integer()
  if (!is.null(saved_id) && nzchar(as.character(saved_id)[[1L]])) {
    hit <- match(as.character(saved_id)[[1L]], compounds$compound_id)
    if (!is.na(hit)) selected <- as.integer(hit)
  }
  list(start = as.integer(start), selected = selected, search = search, columns = columns)
}

eic_dt_search_cols <- function(columns) {
  if (is.null(columns) || !length(columns)) return(NULL)
  lapply(columns, function(col) {
    if (is.null(col)) return(NULL)
    value <- if (is.list(col) && !is.null(col$search)) {
      if (is.list(col$search)) col$search$search %||% "" else col$search
    } else {
      ""
    }
    value <- as.character(value %||% "")[[1L]]
    if (is.na(value) || !nzchar(value)) NULL else list(search = value)
  })
}

eic_review_reset_session_caches <- function(eic_cache, ms2_cache, previous_root, current_root) {
  if (identical(previous_root, current_root)) return(FALSE)
  rm(list = ls(eic_cache), envir = eic_cache)
  rm(list = ls(ms2_cache), envir = ms2_cache)
  TRUE
}

eic_filter_compounds <- function(compounds, status_filter = "all") {
  if (is.null(compounds) || !nrow(compounds)) return(compounds)
  status_filter <- trim_to_null(status_filter) %||% "all"
  if (identical(status_filter, "pending")) {
    return(compounds[compounds$review_status %in% c("needs_review", "partially_accepted"), , drop = FALSE])
  }
  if (identical(status_filter, "reviewed")) {
    return(compounds[!compounds$review_status %in% c("needs_review", "partially_accepted"), , drop = FALSE])
  }
  compounds
}

eic_review_rejection_reasons <- function() {
  c(
    "Retention time mismatch" = "wrong_rt",
    "Poor EIC peak shape" = "poor_peak_shape",
    "Intensity too low" = "intensity_too_low",
    "Mass error too high" = "mass_error_too_high",
    "Likely interference" = "likely_interference",
    "Duplicate detection" = "duplicate_detection",
    "Not selected (a better candidate exists)" = "not_selected",
    "Sample–metabolite mapping error" = "wrong_mapping",
    "MS2 signal too low" = "ms2_signal_too_low",
    "MS2 has too few peaks (precursor only)" = "ms2_precursor_only",
    "MS2 peak explainability too poor" = "ms2_explainability_poor",
    "Other" = "other"
  )
}

eic_next_visible_compound_id <- function(compounds, current_id) {
  if (is.null(compounds) || !nrow(compounds)) return(NULL)
  ids <- as.character(compounds$compound_id)
  current_id <- as.character(current_id %||% "")[[1L]]
  if (!nzchar(current_id)) return(NULL)
  hit <- match(current_id, ids)
  if (is.na(hit) || hit >= length(ids)) return(NULL)
  ids[[hit + 1L]]
}

eic_next_compound_after_finish <- function(before_compounds, after_compounds, finished_id) {
  next_id <- eic_next_visible_compound_id(before_compounds, finished_id)
  if (is.null(next_id)) return(NULL)
  if (is.null(after_compounds) || !nrow(after_compounds)) return(NULL)
  if (!next_id %in% as.character(after_compounds$compound_id)) return(NULL)
  next_id
}

eic_stale_output_ids <- function(registered_ids, current_ids) {
  registered_ids <- unique(as.character(registered_ids %||% character()))
  current_ids <- unique(as.character(current_ids %||% character()))
  setdiff(registered_ids, current_ids)
}

eic_candidate_decision_choices <- function() {
  c(
    "Undecided" = "undecided",
    "Accept RT&MS2" = "accepted",
    "Accept MS2-only" = "accepted_ms2_only",
    "Reject" = "rejected"
  )
}

eic_candidate_decision_label <- function(decision) {
  labels <- c(
    undecided = "Undecided",
    accepted = "Accept RT&MS2",
    accepted_ms2_only = "Accept MS2-only",
    rejected = "Rejected"
  )
  unname(labels[decision] %||% decision)
}

eic_collect_candidate_decisions <- function(ids, decisions, reasons) {
  ids <- as.character(ids %||% character())
  decisions <- as.character(decisions %||% character())
  reasons <- as.character(reasons %||% character())
  accepted_ids <- character()
  ms2_only_ids <- character()
  explicit_rejections <- character()
  if (!length(ids)) {
    return(list(
      accepted_ids = accepted_ids,
      ms2_only_ids = ms2_only_ids,
      explicit_rejections = explicit_rejections
    ))
  }
  if (length(decisions) != length(ids)) {
    stop("The number of candidate decisions does not match the candidate IDs.", call. = FALSE)
  }
  if (length(reasons) != length(ids)) {
    stop("The number of rejection reasons does not match the candidate IDs.", call. = FALSE)
  }
  for (i in seq_along(ids)) {
    decision <- decisions[[i]] %||% "undecided"
    reason <- reasons[[i]] %||% ""
    if (identical(decision, "accepted")) {
      accepted_ids <- c(accepted_ids, ids[[i]])
    } else if (identical(decision, "accepted_ms2_only")) {
      ms2_only_ids <- c(ms2_only_ids, ids[[i]])
    } else if (identical(decision, "rejected") && nzchar(reason) && !identical(reason, "not_selected")) {
      explicit_rejections[ids[[i]]] <- reason
    } else if (identical(decision, "rejected") && !nzchar(reason)) {
      stop(paste0("Candidate", ids[[i]], " was set to Reject; please provide a reason."), call. = FALSE)
    }
  }
  list(
    accepted_ids = accepted_ids,
    ms2_only_ids = ms2_only_ids,
    explicit_rejections = explicit_rejections
  )
}

eic_primary_adducts <- function() {
  c("[M+H]+", "[M-H]-")
}

eic_is_primary_adduct <- function(adduct) {
  as.character(adduct) %in% eic_primary_adducts()
}

eic_primary_adduct_for_mode <- function(ion_mode) {
  ion_mode <- match.arg(ion_mode, c("positive", "negative"))
  if (identical(ion_mode, "positive")) "[M+H]+" else "[M-H]-"
}

eic_trace_line_width <- function(adduct) {
  ifelse(eic_is_primary_adduct(adduct), 3.2, 1.6)
}

eic_filter_trace_contexts <- function(contexts, adducts) {
  if (is.null(contexts) || !nrow(contexts)) return(contexts)
  if (!length(adducts)) return(contexts[0, , drop = FALSE])
  contexts[contexts$adduct %in% adducts, , drop = FALSE]
}

eic_order_candidates_for_display <- function(rows) {
  if (is.null(rows) || !nrow(rows)) return(rows)
  rows[order(!eic_is_primary_adduct(rows$adduct), seq_len(nrow(rows))), , drop = FALSE]
}

eic_visible_adduct_rows <- function(rows, show_other = FALSE) {
  if (is.null(rows) || !nrow(rows)) return(rows)
  visible <- if (isTRUE(show_other)) rows else rows[eic_is_primary_adduct(rows$adduct), , drop = FALSE]
  eic_order_candidates_for_display(visible)
}

eic_full_gradient_empty_message <- function(ion_mode, missing_primary = FALSE) {
  mode_label <- if (identical(ion_mode, "positive")) "ESI+" else "ESI-"
  if (isTRUE(missing_primary)) {
    return(paste0(
      mode_label, " primary adduct not shown", eic_primary_adduct_for_mode(ion_mode),
      '. Turn on "Show other adducts".'
    ))
  }
  paste0(mode_label, " no raw data with finished peak detection mapped to this metabolite")
}

eic_combine_adduct_traces <- function(primary, extra) {
  pieces <- list()
  if (!is.null(primary) && nrow(primary)) pieces[[length(pieces) + 1L]] <- primary
  if (!is.null(extra) && nrow(extra)) pieces[[length(pieces) + 1L]] <- extra
  if (length(pieces)) return(do.call(rbind, pieces))
  if (!is.null(primary)) return(primary)
  if (!is.null(extra)) return(extra)
  data.frame()
}

eic_review_target_summary <- function(project_root, ion_mode, compound_id = NULL) {
  ion_mode <- match.arg(ion_mode, c("positive", "negative"))
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  method_id <- db_get_active_method(conn)$id[[1L]]
  compound_filter <- ""
  params <- list(method_id, ion_mode, ion_mode, method_id, ion_mode)
  if (!is.null(compound_id) && nzchar(as.character(compound_id)[[1L]])) {
    compound_filter <- "AND c.compound_id = ?"
    params <- c(params, as.character(compound_id)[[1L]])
  }
  rows <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT c.compound_id, c.preferred_name, c.uploaded_name, it.id AS ion_target_fk, it.ion_target_id, it.ion_mode, it.adduct,",
      "it.theoretical_mz, rr.reference_rt_min, samples.sample_count,",
      "COALESCE(matches.matched_peak_count, 0) AS matched_peak_count,",
      "COALESCE(matches.candidate_count, 0) AS candidate_count,",
      "COALESCE(matches.candidates_with_ms2, 0) AS candidates_with_ms2,",
      "COALESCE(matches.accepted_count, 0) AS accepted_count,",
      "COALESCE(matches.rejected_count, 0) AS rejected_count,",
      "COALESCE(matches.not_selected_count, 0) AS not_selected_count,",
      "tr.status AS target_review_status, tr.review_note AS target_review_note",
      "FROM compounds c",
      "JOIN ion_targets it ON it.compound_fk = c.id AND it.method_config_fk = ?",
      "AND it.ion_mode = ? AND it.status != 'excluded' AND it.deleted_at IS NULL",
      "JOIN (",
      "  SELECT m.compound_fk, COUNT(DISTINCT rf.id) AS sample_count",
      "  FROM raw_file_compound_mappings m",
      "  JOIN raw_files rf ON rf.id = m.raw_file_fk AND rf.ion_mode = ? AND rf.deleted_at IS NULL",
      "  JOIN raw_processing_runs r ON r.raw_file_fk = rf.id AND r.is_current = 1 AND r.status = 'completed'",
      "  WHERE m.deleted_at IS NULL",
      "  GROUP BY m.compound_fk",
      ") samples ON samples.compound_fk = c.id",
      "LEFT JOIN reference_retention_times rr ON rr.compound_fk = c.id AND rr.method_config_fk = ?",
      "AND rr.ion_mode = ? AND rr.deleted_at IS NULL",
      "LEFT JOIN ion_target_reviews tr ON tr.ion_target_fk = it.id",
      "LEFT JOIN (",
      "  SELECT cm.ion_target_fk,",
      "    COUNT(DISTINCT cm.id) AS matched_peak_count,",
      "    COUNT(DISTINCT CASE WHEN a.id IS NOT NULL THEN cm.id END) AS candidate_count,",
      "    COUNT(DISTINCT CASE WHEN a.id IS NOT NULL THEN cm.id END) AS candidates_with_ms2,",
      "    COUNT(DISTINCT CASE WHEN a.id IS NOT NULL AND cr.decision IN ('accepted', 'accepted_ms2_only') THEN cm.id END) AS accepted_count,",
      "    COUNT(DISTINCT CASE WHEN a.id IS NOT NULL AND cr.decision = 'rejected' THEN cm.id END) AS rejected_count,",
      "    COUNT(DISTINCT CASE WHEN a.id IS NOT NULL AND cr.decision = 'rejected' AND cr.rejection_reason = 'not_selected' THEN cm.id END) AS not_selected_count",
      "  FROM ion_peak_candidate_matches cm",
      "  JOIN raw_processing_runs r ON r.id = cm.processing_run_fk AND r.is_current = 1 AND r.status = 'completed'",
      "  JOIN raw_file_compound_mappings m ON m.id = cm.mapping_fk AND m.deleted_at IS NULL",
      "  LEFT JOIN peak_ms2_associations a ON a.candidate_match_fk = cm.id",
      "  LEFT JOIN eic_candidate_reviews cr ON cr.candidate_match_fk = cm.id",
      "  GROUP BY cm.ion_target_fk",
      ") matches ON matches.ion_target_fk = it.id",
      "WHERE c.project_fk = 1 AND c.review_status = 'approved' AND c.deleted_at IS NULL",
      compound_filter,
      "ORDER BY c.preferred_name COLLATE NOCASE, it.theoretical_mz"
    ),
    params = params
  )
  if (!nrow(rows)) return(rows)
  rows$undecided_count <- pmax(0L, rows$candidate_count - rows$accepted_count - rows$rejected_count)
  rows$review_status <- vapply(seq_len(nrow(rows)), function(i) {
    manual <- rows$target_review_status[[i]]
    if (!rows$candidate_count[[i]]) {
      if (!is.na(manual) && manual %in% c("not_detected", "not_measured", "blocked")) return(manual)
      if (rows$matched_peak_count[[i]] > 0L) return("no_ms2_candidate")
      if (!is.na(manual) && identical(manual, "not_selected")) return(manual)
      return("no_candidate")
    }
    if (!is.na(manual) && manual %in% c("not_detected", "not_measured", "not_selected", "blocked") &&
        rows$accepted_count[[i]] == 0L && rows$undecided_count[[i]] == 0L) return(manual)
    if (rows$undecided_count[[i]] > 0L) return("needs_review")
    if (rows$accepted_count[[i]] > 0L) return("accepted")
    "needs_review"
  }, character(1L))
  rows
}

eic_review_compound_status <- function(target_statuses) {
  target_statuses <- unique(stats::na.omit(as.character(target_statuses)))
  if (!length(target_statuses)) return("no_candidate")
  if (all(c("needs_review", "accepted") %in% target_statuses)) return("partially_accepted")
  if ("needs_review" %in% target_statuses) return("needs_review")
  if ("accepted" %in% target_statuses) return("accepted")
  if (all(target_statuses %in% c("not_selected", "no_candidate", "no_ms2_candidate"))) {
    if ("no_ms2_candidate" %in% target_statuses) return("no_ms2_candidate")
    return("not_selected")
  }
  priority <- c("blocked", "not_detected", "not_measured", "no_ms2_candidate", "not_selected", "no_candidate")
  matched <- priority[priority %in% target_statuses]
  if (length(matched)) matched[[1L]] else target_statuses[[1L]]
}

eic_review_order_targets <- function(targets) {
  if (!nrow(targets)) return(targets)
  status_priority <- c(
    needs_review = 1L,
    accepted = 2L,
    blocked = 4L,
    not_detected = 5L,
    not_measured = 6L,
      no_ms2_candidate = 7L,
      not_selected = 8L,
      no_candidate = 9L
  )
  priority <- unname(status_priority[targets$review_status])
  priority[is.na(priority) & targets$candidate_count > 0L] <- 3L
  priority[is.na(priority)] <- 9L
  targets[order(
    priority,
    -targets$candidate_count,
    -targets$candidates_with_ms2,
    targets$theoretical_mz,
    na.last = TRUE
  ), , drop = FALSE]
}

eic_review_workspace <- function(project_root, ion_mode) {
  targets <- eic_review_target_summary(project_root, ion_mode)
  if (!nrow(targets)) {
    return(list(targets = targets, compounds = data.frame(), summary = list(
      compounds = 0L, reviewed = 0L, needs_review = 0L, no_candidate = 0L,
      multiple_candidates = 0L, accepted_without_ms2 = 0L, ready_for_ms2 = 0L
    )))
  }
  compound_ids <- unique(targets$compound_id)
  compounds <- do.call(rbind, lapply(compound_ids, function(compound_id) {
    x <- targets[targets$compound_id == compound_id, , drop = FALSE]
    status <- eic_review_compound_status(x$review_status)
    data.frame(
      compound_id = compound_id,
      preferred_name = x$preferred_name[[1L]],
      uploaded_name = x$uploaded_name[[1L]],
      ion_target_count = nrow(x),
      theoretical_mz = paste(format(round(x$theoretical_mz, 6), trim = TRUE), collapse = "; "),
      adducts = paste(x$adduct, collapse = "; "),
      reference_rt_min = if (all(is.na(x$reference_rt_min))) NA_real_ else x$reference_rt_min[which(!is.na(x$reference_rt_min))[[1L]]],
      sample_count = max(x$sample_count),
      candidate_count = sum(x$candidate_count),
      candidates_with_ms2 = sum(x$candidates_with_ms2),
      review_status = status,
      stringsAsFactors = FALSE
    )
  }))
  accepted_without_ms2 <- sum(targets$accepted_count > 0L & targets$candidates_with_ms2 == 0L)
  ready_for_ms2 <- sum(targets$accepted_count > 0L & targets$candidates_with_ms2 > 0L)
  list(
    targets = targets,
    compounds = compounds,
    summary = list(
      compounds = nrow(compounds),
      reviewed = sum(compounds$review_status %in% c("accepted", "not_selected", "not_detected", "not_measured", "no_candidate", "no_ms2_candidate")),
      needs_review = sum(compounds$review_status %in% c("needs_review", "partially_accepted")),
      no_candidate = sum(compounds$review_status %in% c("no_candidate", "no_ms2_candidate")),
      multiple_candidates = sum(compounds$candidate_count > 1L),
      accepted_without_ms2 = accepted_without_ms2,
      ready_for_ms2 = ready_for_ms2
    )
  )
}

eic_review_workspace_combined <- function(project_root, ion_modes = c("positive", "negative")) {
  ion_modes <- intersect(unique(as.character(ion_modes)), c("positive", "negative"))
  target_sets <- lapply(ion_modes, function(mode) eic_review_target_summary(project_root, mode))
  target_sets <- target_sets[vapply(target_sets, nrow, integer(1L)) > 0L]
  if (!length(target_sets)) {
    return(list(targets = data.frame(), compounds = data.frame(), summary = list(
      compounds = 0L, reviewed = 0L, needs_review = 0L, no_candidate = 0L,
      multiple_candidates = 0L, accepted_without_ms2 = 0L, ready_for_ms2 = 0L
    )))
  }
  targets <- do.call(rbind, target_sets)
  rownames(targets) <- NULL
  compound_ids <- unique(targets$compound_id)
  compounds <- do.call(rbind, lapply(compound_ids, function(compound_id) {
    x <- targets[targets$compound_id == compound_id, , drop = FALSE]
    positive <- x[x$ion_mode == "positive", , drop = FALSE]
    negative <- x[x$ion_mode == "negative", , drop = FALSE]
    format_mode_value <- function(rows, field, digits = NULL) {
      if (!nrow(rows)) return("—")
      values <- rows[[field]]
      if (!is.null(digits)) values <- format(round(values, digits), trim = TRUE)
      paste(values, collapse = "; ")
    }
    rt_values <- x$reference_rt_min[is.finite(x$reference_rt_min)]
    data.frame(
      compound_id = compound_id,
      preferred_name = x$preferred_name[[1L]],
      uploaded_name = x$uploaded_name[[1L]],
      ion_modes = paste(c(if (nrow(positive)) "ESI+" else NULL, if (nrow(negative)) "ESI-" else NULL), collapse = " / "),
      ion_target_count = nrow(x),
      positive_targets = nrow(positive),
      negative_targets = nrow(negative),
      theoretical_mz = paste(format(round(x$theoretical_mz, 6), trim = TRUE), collapse = "; "),
      positive_mz = format_mode_value(positive, "theoretical_mz", 6L),
      negative_mz = format_mode_value(negative, "theoretical_mz", 6L),
      adducts = paste(x$adduct, collapse = "; "),
      positive_adducts = format_mode_value(positive, "adduct"),
      negative_adducts = format_mode_value(negative, "adduct"),
      reference_rt_min = if (!length(rt_values)) NA_real_ else rt_values[[1L]],
      sample_count = max(x$sample_count),
      candidate_count = sum(x$candidate_count),
      positive_candidates = sum(positive$candidate_count),
      negative_candidates = sum(negative$candidate_count),
      candidates_with_ms2 = sum(x$candidates_with_ms2),
      accepted_count = sum(x$accepted_count),
      review_status = eic_review_compound_status(x$review_status),
      stringsAsFactors = FALSE
    )
  }))
  compounds <- compounds[order(compounds$preferred_name, compounds$compound_id), , drop = FALSE]
  rownames(compounds) <- NULL
  list(
    targets = targets,
    compounds = compounds,
    summary = list(
      compounds = nrow(compounds),
      reviewed = sum(compounds$review_status %in% c("accepted", "not_selected", "not_detected", "not_measured", "no_candidate", "no_ms2_candidate")),
      needs_review = sum(compounds$review_status %in% c("needs_review", "partially_accepted")),
      no_candidate = sum(compounds$review_status %in% c("no_candidate", "no_ms2_candidate")),
      multiple_candidates = sum(compounds$candidate_count > 1L),
      accepted_without_ms2 = sum(targets$accepted_count > 0L & targets$candidates_with_ms2 == 0L),
      ready_for_ms2 = sum(targets$accepted_count > 0L & targets$candidates_with_ms2 > 0L)
    )
  )
}

eic_review_compound_candidates <- function(project_root, compound_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  method_id <- db_get_active_method(conn)$id[[1L]]
  rows <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT cm.id AS candidate_match_fk, cm.candidate_match_id, cm.candidate_rank, cm.match_score,",
      "cm.mass_error_ppm, cm.rt_error_min, cm.reference_rt_min, cm.match_strategy,",
      "c.compound_id, c.preferred_name, c.uploaded_name, c.molecular_formula, c.monoisotopic_mass,",
      "it.ion_target_id, it.ion_mode, it.adduct, it.charge, it.theoretical_mz,",
      "dp.detected_peak_id, dp.mz, dp.mz_min, dp.mz_max, dp.apex_rt_min, dp.rt_min, dp.rt_max,",
      "dp.peak_area, dp.apex_intensity, dp.signal_to_noise, dp.peak_width_sec, dp.gaussian_fit,",
      "dp.quality_score, dp.quality_status, rf.raw_file_id, rf.sample_name, rf.original_file_name,",
      "COUNT(DISTINCT a.source_ms2_fk) AS ms2_count,",
      "MAX(CASE WHEN a.is_primary = 1 THEN s.source_spectrum_id END) AS primary_spectrum_id,",
      "COALESCE(cr.decision, 'undecided') AS decision, cr.rejection_reason, cr.review_note, cr.reviewed_at",
      "FROM compounds c",
      "JOIN ion_targets it ON it.compound_fk = c.id AND it.method_config_fk = ?",
      "AND it.status != 'excluded' AND it.deleted_at IS NULL",
      "JOIN ion_peak_candidate_matches cm ON cm.ion_target_fk = it.id",
      "JOIN raw_processing_runs r ON r.id = cm.processing_run_fk AND r.is_current = 1 AND r.status = 'completed'",
      "JOIN detected_chrom_peaks dp ON dp.id = cm.detected_peak_fk",
      "JOIN raw_files rf ON rf.id = r.raw_file_fk AND rf.deleted_at IS NULL",
      "JOIN peak_ms2_associations a ON a.candidate_match_fk = cm.id",
      "JOIN source_ms2_spectra s ON s.id = a.source_ms2_fk",
      "LEFT JOIN eic_candidate_reviews cr ON cr.candidate_match_fk = cm.id",
      "WHERE c.compound_id = ? AND c.deleted_at IS NULL",
      "GROUP BY cm.id, cr.id",
      "ORDER BY CASE it.ion_mode WHEN 'positive' THEN 1 ELSE 2 END, dp.apex_rt_min, it.theoretical_mz, rf.sample_name, cm.candidate_rank"
    ),
    params = list(method_id, compound_id)
  )
  if (!nrow(rows)) return(rows)
  mode_index <- ave(seq_len(nrow(rows)), rows$ion_mode, FUN = seq_along)
  rows$candidate_label <- paste0(ifelse(rows$ion_mode == "positive", "P", "N"), sprintf("%02d", mode_index))
  rows$mass_delta_mda <- (rows$mz - rows$theoretical_mz) * 1000
  rows
}

eic_candidate_recommendation_thresholds <- function() {
  list(
    min_quality_score = 0.75,
    min_signal_to_noise = 10,
    min_ms2_peak_coverage = 20,
    min_ms2_intensity_coverage = 50
  )
}

eic_candidate_recommendation_rule <- function(quality_status, quality_score, signal_to_noise,
                                               ms2_count, peak_coverage, intensity_coverage,
                                               thresholds = eic_candidate_recommendation_thresholds()) {
  reasons <- character()
  if (!identical(as.character(quality_status), "qualified") ||
      !is.finite(quality_score) || quality_score < thresholds$min_quality_score) {
    reasons <- c(reasons, "EIC peak shape/quality below threshold")
  }
  if (!is.finite(signal_to_noise) || signal_to_noise < thresholds$min_signal_to_noise) {
    reasons <- c(reasons, "S/N too low")
  }
  if (!is.finite(ms2_count) || ms2_count < 1L) reasons <- c(reasons, "No Source MS2")
  if (!is.finite(peak_coverage) || peak_coverage < thresholds$min_ms2_peak_coverage) {
    reasons <- c(reasons, "MS2 peak-count explanation too low or unavailable")
  }
  if (!is.finite(intensity_coverage) || intensity_coverage < thresholds$min_ms2_intensity_coverage) {
    reasons <- c(reasons, "MS2 intensity explanation too low or unavailable")
  }
  quality_component <- if (is.finite(quality_score)) quality_score else 0
  sn_component <- if (is.finite(signal_to_noise) && signal_to_noise > 0) pmin(signal_to_noise / 20, 1) else 0
  ms2_component <- if (is.finite(intensity_coverage)) pmin(intensity_coverage / 100, 1) else 0
  list(
    recommended = !length(reasons),
    score = round(100 * (0.35 * quality_component + 0.2 * sn_component + 0.45 * ms2_component), 1),
    reason = if (length(reasons)) paste(reasons, collapse = "; ") else "EIC peak shape, signal, and MS2 explanation all meet the recommendation thresholds"
  )
}

eic_review_candidate_recommendations <- function(project_root, candidates, cache_only = FALSE) {
  if (is.null(candidates) || !nrow(candidates)) return(candidates)
  required <- c("candidate_match_id", "quality_status", "quality_score", "signal_to_noise", "ms2_count")
  missing <- setdiff(required, names(candidates))
  if (length(missing)) stop("Candidate data is missing recommendation fields: ", paste(missing, collapse = ", "), call. = FALSE)
  thresholds <- eic_candidate_recommendation_thresholds()
  candidates$ms2_peak_coverage <- NA_real_
  candidates$ms2_intensity_coverage <- NA_real_
  candidates$recommendation_score <- NA_real_
  candidates$recommended <- FALSE
  candidates$recommendation_reason <- ""
  candidates$recommendation_spectrum_id <- NA_character_
  annotations <- list()
  for (i in seq_len(nrow(candidates))) {
    if (is.finite(candidates$ms2_count[[i]]) && candidates$ms2_count[[i]] >= 1L) {
      spectrum_id <- if ("primary_spectrum_id" %in% names(candidates)) candidates$primary_spectrum_id[[i]] else NA_character_
      if (is.na(spectrum_id) || !nzchar(spectrum_id)) {
        spectra <- tryCatch(eic_review_ms2_spectra(project_root, candidates$candidate_match_id[[i]]), error = function(e) data.frame())
        primary <- if (nrow(spectra)) spectra[spectra$is_primary == 1L, , drop = FALSE] else data.frame()
        if (!nrow(primary) && nrow(spectra)) primary <- spectra[1L, , drop = FALSE]
        if (nrow(primary)) spectrum_id <- primary$source_spectrum_id[[1L]]
      }
      annotation <- if (!is.na(spectrum_id) && nzchar(spectrum_id)) {
        candidates$recommendation_spectrum_id[[i]] <- spectrum_id
        if (isTRUE(cache_only)) {
          read_rmassbank_annotation_cache(project_root, candidates$candidate_match_id[[i]], spectrum_id)
        } else {
          tryCatch(annotate_source_ms2_rmassbank(project_root, candidates$candidate_match_id[[i]], spectrum_id), error = function(e) NULL)
        }
      } else NULL
      if (!is.null(annotation)) annotations[[candidates$candidate_match_id[[i]]]] <- list(annotation)
      if (!is.null(annotation) && identical(annotation$status, "completed") && !is.null(annotation$summary)) {
        candidates$ms2_peak_coverage[[i]] <- annotation$summary$peak_coverage
        candidates$ms2_intensity_coverage[[i]] <- annotation$summary$intensity_coverage
      }
    }
    decision <- eic_candidate_recommendation_rule(
      candidates$quality_status[[i]], candidates$quality_score[[i]], candidates$signal_to_noise[[i]],
      candidates$ms2_count[[i]], candidates$ms2_peak_coverage[[i]], candidates$ms2_intensity_coverage[[i]], thresholds
    )
    candidates$recommendation_score[[i]] <- decision$score
    candidates$recommended[[i]] <- decision$recommended
    candidates$recommendation_reason[[i]] <- decision$reason
  }
  attr(candidates, "primary_annotations") <- annotations
  candidates
}

eic_review_compound_trace_context <- function(project_root, compound_id, ion_mode) {
  ion_mode <- match.arg(ion_mode, c("positive", "negative"))
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  method_id <- db_get_active_method(conn)$id[[1L]]
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT DISTINCT rf.raw_file_id, rf.sample_name, rf.original_file_name, rf.stored_relative_path,",
      "rf.start_rt_min, rf.end_rt_min, it.ion_target_id, it.adduct, it.theoretical_mz, rr.reference_rt_min",
      "FROM compounds c",
      "JOIN ion_targets it ON it.compound_fk = c.id AND it.method_config_fk = ? AND it.ion_mode = ?",
      "AND it.status != 'excluded' AND it.deleted_at IS NULL",
      "JOIN raw_file_compound_mappings m ON m.compound_fk = c.id AND m.deleted_at IS NULL",
      "JOIN raw_files rf ON rf.id = m.raw_file_fk AND rf.ion_mode = ? AND rf.deleted_at IS NULL",
      "JOIN raw_processing_runs r ON r.raw_file_fk = rf.id AND r.is_current = 1 AND r.status = 'completed'",
      "LEFT JOIN reference_retention_times rr ON rr.compound_fk = c.id",
      "AND rr.method_config_fk = it.method_config_fk AND rr.ion_mode = it.ion_mode AND rr.deleted_at IS NULL",
      "WHERE c.compound_id = ? AND c.deleted_at IS NULL",
      "ORDER BY rf.sample_name, rf.raw_file_id, it.theoretical_mz"
    ),
    params = list(method_id, ion_mode, ion_mode, compound_id)
  )
}

eic_downsample_scan_indices <- function(n, max_points = 900L) {
  n <- as.integer(n)
  max_points <- as.integer(max_points)
  if (!is.finite(n) || n <= 0L) return(integer())
  if (!is.finite(max_points) || max_points < 1L || n <= max_points) return(seq_len(n))
  idx <- as.integer(round((seq_len(max_points) - 1L) * (n - 1L) / (max_points - 1L) + 1L))
  idx[[1L]] <- 1L
  idx[[max_points]] <- n
  idx
}

eic_trace_cache_path <- function(project_root, compound_id, ion_mode, contexts, ppm) {
  mtimes <- ""
  if (nrow(contexts) && "stored_relative_path" %in% names(contexts)) {
    paths <- unique(file.path(normalize_project_path(project_root, must_work = FALSE), contexts$stored_relative_path))
    info <- file.info(paths)
    mtimes <- paste(as.character(info$mtime), collapse = "|")
  }
  key <- digest::digest(
    paste(
      compound_id, ion_mode, ppm, mtimes,
      paste(contexts$raw_file_id, contexts$ion_target_id, round(contexts$theoretical_mz, 6), sep = ":", collapse = "|"),
      sep = "|"
    ),
    algo = "sha256", serialize = FALSE
  )
  file.path(normalize_project_path(project_root), "cache", "eic", paste0(key, ".rds"))
}

write_eic_trace_cache <- function(project_root, compound_id, ion_mode, contexts, ppm, traces) {
  path <- eic_trace_cache_path(project_root, compound_id, ion_mode, contexts, ppm)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(traces, path)
  invisible(path)
}

read_eic_trace_cache <- function(project_root, compound_id, ion_mode, contexts, ppm) {
  path <- eic_trace_cache_path(project_root, compound_id, ion_mode, contexts, ppm)
  if (!file.exists(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) NULL)
}

eic_traces_from_scan_peaks <- function(scan_peaks, retention_time, file_contexts, ion_mode, ppm = 10) {
  if (!length(scan_peaks) || is.null(file_contexts) || !nrow(file_contexts)) return(data.frame())
  if (!is.list(scan_peaks)) scan_peaks <- list(scan_peaks)
  n_scans <- length(scan_peaks)
  n_targets <- nrow(file_contexts)
  lo <- file_contexts$theoretical_mz * (1 - ppm / 1e6)
  hi <- file_contexts$theoretical_mz * (1 + ppm / 1e6)
  intensity <- matrix(0, n_scans, n_targets)
  for (s in seq_len(n_scans)) {
    peaks <- scan_peaks[[s]]
    if (is.null(peaks) || !NROW(peaks)) next
    mz <- peaks[, 1L]
    ints <- peaks[, 2L]
    for (t in seq_len(n_targets)) {
      keep <- mz >= lo[[t]] & mz <= hi[[t]]
      if (any(keep)) intensity[s, t] <- sum(ints[keep], na.rm = TRUE)
    }
  }
  traces <- lapply(seq_len(n_targets), function(i) {
    sample_name <- file_contexts$sample_name[[i]] %||% file_contexts$raw_file_id[[i]]
    data.frame(
      ion_mode = ion_mode,
      raw_file_id = file_contexts$raw_file_id[[i]],
      sample_name = sample_name,
      ion_target_id = file_contexts$ion_target_id[[i]],
      adduct = file_contexts$adduct[[i]],
      theoretical_mz = file_contexts$theoretical_mz[[i]],
      reference_rt_min = file_contexts$reference_rt_min[[i]],
      rt_min = retention_time,
      intensity = intensity[, i],
      trace_label = paste0(file_contexts$adduct[[i]], " · ", sample_name),
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, traces)
}

raw_file_eic_trace_contexts <- function(project_root, raw_file_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  method_id <- db_get_active_method(conn)$id[[1L]]
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT DISTINCT c.compound_id, rf.raw_file_id, rf.sample_name, rf.original_file_name, rf.stored_relative_path,",
      "rf.ion_mode, it.ion_target_id, it.adduct, it.theoretical_mz, rr.reference_rt_min",
      "FROM raw_files rf",
      "JOIN raw_processing_runs r ON r.raw_file_fk = rf.id AND r.is_current = 1 AND r.status = 'completed'",
      "JOIN raw_file_compound_mappings m ON m.raw_file_fk = rf.id AND m.deleted_at IS NULL",
      "JOIN compounds c ON c.id = m.compound_fk AND c.deleted_at IS NULL",
      "JOIN ion_targets it ON it.compound_fk = c.id AND it.method_config_fk = ? AND it.ion_mode = rf.ion_mode",
      "AND it.status != 'excluded' AND it.deleted_at IS NULL",
      "LEFT JOIN reference_retention_times rr ON rr.compound_fk = c.id",
      "AND rr.method_config_fk = it.method_config_fk AND rr.ion_mode = it.ion_mode AND rr.deleted_at IS NULL",
      "WHERE rf.raw_file_id = ? AND rf.deleted_at IS NULL",
      "ORDER BY c.preferred_name COLLATE NOCASE, it.theoretical_mz"
    ),
    params = list(method_id, raw_file_id)
  )
}

extract_raw_file_eic_traces <- function(project_root, raw_file_id, file_contexts, ppm = 10, max_points = 900L,
                                        extract_file = NULL) {
  if (is.function(extract_file)) {
    return(extract_file(project_root, raw_file_id, file_contexts, ppm, max_points))
  }
  if (is.null(file_contexts) || !nrow(file_contexts)) return(data.frame())
  source_path <- file.path(project_root, file_contexts$stored_relative_path[[1L]])
  if (!file.exists(source_path)) return(data.frame())
  handle <- suppressWarnings(mzR::openMSfile(source_path))
  extracted <- tryCatch({
    header <- mzR::header(handle)
    scans <- which(header$msLevel == 1L)
    if (!length(scans)) return(NULL)
    keep <- eic_downsample_scan_indices(length(scans), max_points)
    scans <- scans[keep]
    list(peaks = mzR::peaks(handle, scans), rt = header$retentionTime[scans] / 60)
  }, finally = {
    try(mzR::close(handle), silent = TRUE)
  })
  if (is.null(extracted)) return(data.frame())
  eic_traces_from_scan_peaks(extracted$peaks, extracted$rt, file_contexts, file_contexts$ion_mode[[1L]], ppm)
}

raw_file_primary_ms2_pairs <- function(project_root, raw_file_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT DISTINCT cm.candidate_match_id, s.source_spectrum_id",
      "FROM peak_ms2_associations a",
      "JOIN ion_peak_candidate_matches cm ON cm.id = a.candidate_match_fk",
      "JOIN source_ms2_spectra s ON s.id = a.source_ms2_fk",
      "JOIN raw_files rf ON rf.id = s.raw_file_fk",
      "JOIN raw_processing_runs r ON r.id = cm.processing_run_fk AND r.is_current = 1 AND r.status = 'completed'",
      "WHERE rf.raw_file_id = ? AND a.is_primary = 1"
    ),
    params = list(raw_file_id)
  )
}

warm_raw_files_review_caches <- function(project_root, raw_file_ids, extract_file = NULL,
                                         annotate = NULL, ppm = 10, max_points = 900L) {
  raw_file_ids <- unique(as.character(raw_file_ids))
  raw_file_ids <- raw_file_ids[!is.na(raw_file_ids) & nzchar(raw_file_ids)]
  if (!length(raw_file_ids)) return(list(compounds = 0L, annotations = 0L))
  if (!is.function(annotate)) annotate <- annotate_source_ms2_rmassbank
  seed_contexts <- lapply(raw_file_ids, function(raw_file_id) {
    raw_file_eic_trace_contexts(project_root, raw_file_id)
  })
  seed_contexts <- seed_contexts[vapply(seed_contexts, nrow, integer(1L)) > 0L]
  if (!length(seed_contexts)) return(list(compounds = 0L, annotations = 0L))
  pairs <- unique(do.call(rbind, lapply(seed_contexts, function(rows) {
    rows[, c("compound_id", "ion_mode"), drop = FALSE]
  })))
  compound_contexts <- list()
  needed_files <- character()
  for (i in seq_len(nrow(pairs))) {
    contexts <- tryCatch(
      eic_review_compound_trace_context(project_root, pairs$compound_id[[i]], pairs$ion_mode[[i]]),
      error = function(e) data.frame()
    )
    if (!nrow(contexts)) next
    contexts$compound_id <- pairs$compound_id[[i]]
    contexts$ion_mode <- pairs$ion_mode[[i]]
    compound_contexts[[length(compound_contexts) + 1L]] <- contexts
    needed_files <- c(needed_files, contexts$raw_file_id)
  }
  needed_files <- unique(needed_files)
  all_contexts <- if (length(compound_contexts)) do.call(rbind, compound_contexts) else data.frame()
  file_traces <- list()
  for (file_id in needed_files) {
    file_contexts <- all_contexts[all_contexts$raw_file_id == file_id, , drop = FALSE]
    file_traces[[file_id]] <- extract_raw_file_eic_traces(
      project_root, file_id, file_contexts, ppm, max_points, extract_file
    )
  }
  for (i in seq_along(compound_contexts)) {
    contexts <- compound_contexts[[i]]
    traces <- lapply(unique(contexts$raw_file_id), function(file_id) {
      rows <- file_traces[[file_id]]
      if (is.null(rows) || !nrow(rows)) return(NULL)
      if ("ion_target_id" %in% names(rows)) {
        rows <- rows[rows$ion_target_id %in% contexts$ion_target_id, , drop = FALSE]
      }
      rows
    })
    if (any(vapply(traces, is.null, logical(1L)))) next
    combined <- do.call(rbind, traces)
    if (is.null(combined) || !nrow(combined)) next
    write_eic_trace_cache(
      project_root, contexts$compound_id[[1L]], contexts$ion_mode[[1L]],
      contexts, ppm, combined
    )
  }
  annotations <- 0L
  for (raw_file_id in raw_file_ids) {
    ms2_pairs <- raw_file_primary_ms2_pairs(project_root, raw_file_id)
    if (!nrow(ms2_pairs)) next
    for (i in seq_len(nrow(ms2_pairs))) {
      result <- tryCatch(
        annotate(project_root, ms2_pairs$candidate_match_id[[i]], ms2_pairs$source_spectrum_id[[i]]),
        error = function(e) NULL
      )
      if (is.null(result)) next
      write_rmassbank_annotation_cache(
        project_root, ms2_pairs$candidate_match_id[[i]], ms2_pairs$source_spectrum_id[[i]], result
      )
      annotations <- annotations + 1L
    }
  }
  list(compounds = nrow(pairs), annotations = as.integer(annotations))
}

warm_raw_file_review_caches <- function(project_root, raw_file_id, extract_file = NULL,
                                        annotate = NULL, ppm = 10, max_points = 900L) {
  warm_raw_files_review_caches(
    project_root, raw_file_id, extract_file = extract_file, annotate = annotate,
    ppm = ppm, max_points = max_points
  )
}

extract_compound_full_gradient_eic <- function(project_root, compound_id, ion_mode, ppm = 10,
                                               max_points = 900L, adducts = NULL) {
  contexts <- eic_review_compound_trace_context(project_root, compound_id, ion_mode)
  if (!nrow(contexts)) return(data.frame())
  missing_primary <- FALSE
  if (!is.null(adducts)) {
    filtered <- eic_filter_trace_contexts(contexts, adducts)
    if (!nrow(filtered)) {
      if (length(adducts) && all(eic_is_primary_adduct(adducts))) {
        return(structure(data.frame(), missing_primary = TRUE))
      }
      return(data.frame())
    }
    missing_primary <- length(adducts) && all(eic_is_primary_adduct(adducts)) &&
      !any(eic_is_primary_adduct(filtered$adduct))
    contexts <- filtered
  }
  cached <- read_eic_trace_cache(project_root, compound_id, ion_mode, contexts, ppm)
  if (!is.null(cached)) return(cached)
  traces <- list()
  for (raw_file_id in unique(contexts$raw_file_id)) {
    file_contexts <- contexts[contexts$raw_file_id == raw_file_id, , drop = FALSE]
    source_path <- file.path(project_root, file_contexts$stored_relative_path[[1L]])
    if (!file.exists(source_path)) next
    handle <- suppressWarnings(mzR::openMSfile(source_path))
    extracted <- tryCatch({
      header <- mzR::header(handle)
      scans <- which(header$msLevel == 1L)
      if (!length(scans)) return(NULL)
      keep <- eic_downsample_scan_indices(length(scans), max_points)
      scans <- scans[keep]
      scan_peaks <- mzR::peaks(handle, scans)
      list(peaks = scan_peaks, rt = header$retentionTime[scans] / 60)
    }, finally = {
      try(mzR::close(handle), silent = TRUE)
    })
    if (is.null(extracted)) next
    traces[[length(traces) + 1L]] <- eic_traces_from_scan_peaks(
      extracted$peaks, extracted$rt, file_contexts, ion_mode, ppm
    )
  }
  if (!length(traces)) return(data.frame())
  result <- do.call(rbind, traces)
  write_eic_trace_cache(project_root, compound_id, ion_mode, contexts, ppm, result)
  result
}

eic_review_candidates <- function(project_root, ion_target_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT cm.id AS candidate_match_fk, cm.candidate_match_id, cm.candidate_rank, cm.match_score,",
      "cm.mass_error_ppm, cm.rt_error_min, cm.reference_rt_min,",
      "dp.detected_peak_id, dp.mz, dp.mz_min, dp.mz_max, dp.apex_rt_min, dp.rt_min, dp.rt_max,",
      "dp.peak_area, dp.apex_intensity, dp.signal_to_noise, dp.peak_width_sec, dp.quality_score, dp.quality_status,",
      "rf.raw_file_id, rf.sample_name, rf.original_file_name, rf.stored_relative_path,",
      "COUNT(DISTINCT a.source_ms2_fk) AS ms2_count,",
      "MAX(CASE WHEN a.is_primary = 1 THEN s.source_spectrum_id END) AS primary_spectrum_id,",
      "MAX(CASE WHEN a.is_primary = 1 THEN s.precursor_mz END) AS primary_precursor_mz,",
      "MAX(CASE WHEN a.is_primary = 1 THEN s.retention_time_min END) AS primary_ms2_rt_min,",
      "MAX(CASE WHEN a.is_primary = 1 THEN s.collision_energy END) AS primary_collision_energy,",
      "COALESCE(cr.decision, 'undecided') AS decision, cr.rejection_reason, cr.review_note, cr.reviewed_at",
      "FROM ion_peak_candidate_matches cm",
      "JOIN ion_targets it ON it.id = cm.ion_target_fk",
      "JOIN raw_processing_runs r ON r.id = cm.processing_run_fk AND r.is_current = 1 AND r.status = 'completed'",
      "JOIN detected_chrom_peaks dp ON dp.id = cm.detected_peak_fk",
      "JOIN raw_files rf ON rf.id = r.raw_file_fk",
      "JOIN peak_ms2_associations a ON a.candidate_match_fk = cm.id",
      "JOIN source_ms2_spectra s ON s.id = a.source_ms2_fk",
      "LEFT JOIN eic_candidate_reviews cr ON cr.candidate_match_fk = cm.id",
      "WHERE it.ion_target_id = ?",
      "GROUP BY cm.id, cr.id ORDER BY dp.apex_rt_min, rf.sample_name, cm.candidate_rank"
    ),
    params = list(ion_target_id)
  )
}

eic_review_candidate_context <- function(project_root, candidate_match_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  row <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT cm.id, cm.candidate_match_id, cm.reference_rt_min, it.theoretical_mz, it.ion_mode,",
      "dp.mz, dp.apex_rt_min, dp.rt_min, dp.rt_max, rf.stored_relative_path",
      "FROM ion_peak_candidate_matches cm",
      "JOIN ion_targets it ON it.id = cm.ion_target_fk",
      "JOIN detected_chrom_peaks dp ON dp.id = cm.detected_peak_fk",
      "JOIN raw_files rf ON rf.id = dp.raw_file_fk",
      "WHERE cm.candidate_match_id = ?"
    ),
    params = list(candidate_match_id)
  )
  if (nrow(row) != 1L) stop("Cannot find the candidate ion peak.", call. = FALSE)
  row
}

extract_candidate_eic_trace <- function(project_root, candidate_match_id, ppm = 10, padding_min = 0.25) {
  context <- eic_review_candidate_context(project_root, candidate_match_id)
  source_path <- file.path(project_root, context$stored_relative_path[[1L]])
  if (!file.exists(source_path)) stop("The raw file for this candidate peak does not exist.", call. = FALSE)
  handle <- suppressWarnings(mzR::openMSfile(source_path))
  on.exit(mzR::close(handle), add = TRUE)
  header <- mzR::header(handle)
  start_rt <- max(0, context$rt_min[[1L]] - padding_min)
  end_rt <- context$rt_max[[1L]] + padding_min
  scans <- which(header$msLevel == 1L & header$retentionTime / 60 >= start_rt & header$retentionTime / 60 <= end_rt)
  target_mz <- context$theoretical_mz[[1L]]
  tolerance <- target_mz * ppm / 1e6
  intensity <- vapply(scans, function(i) {
    peaks <- mzR::peaks(handle, i)
    if (!nrow(peaks)) return(0)
    sum(peaks[peaks[, 1L] >= target_mz - tolerance & peaks[, 1L] <= target_mz + tolerance, 2L], na.rm = TRUE)
  }, numeric(1L))
  data.frame(
    rt_min = header$retentionTime[scans] / 60,
    intensity = intensity,
    target_mz = target_mz,
    apex_rt_min = context$apex_rt_min[[1L]],
    peak_rt_min = context$rt_min[[1L]],
    peak_rt_max = context$rt_max[[1L]],
    reference_rt_min = context$reference_rt_min[[1L]],
    stringsAsFactors = FALSE
  )
}

eic_review_ms2_spectra <- function(project_root, candidate_match_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT s.source_spectrum_id, s.scan_index, s.precursor_mz, s.precursor_charge,",
      "s.precursor_intensity, s.retention_time_min, s.collision_energy, s.total_ion_current,",
      "s.base_peak_intensity, a.precursor_error_ppm, a.rt_distance_min, a.association_score, a.is_primary,",
      "rf.stored_relative_path",
      "FROM ion_peak_candidate_matches cm",
      "JOIN peak_ms2_associations a ON a.candidate_match_fk = cm.id",
      "JOIN source_ms2_spectra s ON s.id = a.source_ms2_fk",
      "JOIN raw_files rf ON rf.id = s.raw_file_fk",
      "WHERE cm.candidate_match_id = ?",
      "ORDER BY a.is_primary DESC, a.association_score DESC, s.total_ion_current DESC"
    ),
    params = list(candidate_match_id)
  )
}

extract_source_ms2_peaks <- function(project_root, source_spectrum_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  row <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT s.scan_index, s.precursor_mz, s.retention_time_min, rf.stored_relative_path",
      "FROM source_ms2_spectra s JOIN raw_files rf ON rf.id = s.raw_file_fk",
      "WHERE s.source_spectrum_id = ?"
    ),
    params = list(source_spectrum_id)
  )
  DBI::dbDisconnect(conn)
  if (nrow(row) != 1L) stop("Cannot find Source MS2.", call. = FALSE)
  source_path <- file.path(project_root, row$stored_relative_path[[1L]])
  handle <- suppressWarnings(mzR::openMSfile(source_path))
  on.exit(mzR::close(handle), add = TRUE)
  peaks <- mzR::peaks(handle, row$scan_index[[1L]])
  if (!nrow(peaks)) return(data.frame(mz = numeric(), intensity = numeric()))
  data.frame(mz = peaks[, 1L], intensity = peaks[, 2L], stringsAsFactors = FALSE)
}

.mlb_rmassbank_state <- new.env(parent = emptyenv())

rmassbank_annotation_cache_path <- function(project_root, candidate_match_id, source_spectrum_id) {
  key <- digest::digest(
    paste(candidate_match_id, source_spectrum_id, sep = "|"),
    algo = "sha256", serialize = FALSE
  )
  file.path(normalize_project_path(project_root), "cache", "rmassbank", paste0(key, ".rds"))
}

write_rmassbank_annotation_cache <- function(project_root, candidate_match_id, source_spectrum_id, result) {
  path <- rmassbank_annotation_cache_path(project_root, candidate_match_id, source_spectrum_id)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  saveRDS(result, path)
  invisible(path)
}

read_rmassbank_annotation_cache <- function(project_root, candidate_match_id, source_spectrum_id) {
  path <- rmassbank_annotation_cache_path(project_root, candidate_match_id, source_spectrum_id)
  if (!file.exists(path)) return(NULL)
  tryCatch(readRDS(path), error = function(e) NULL)
}

ensure_rmassbank_settings <- function() {
  if (isTRUE(.mlb_rmassbank_state$loaded)) return(invisible())
  RMassBank::loadRmbSettings(system.file("RMB_options.ini", package = "RMassBank"))
  .mlb_rmassbank_state$loaded <- TRUE
  invisible()
}

rmassbank_mode_for_adduct <- function(ion_mode, adduct) {
  key <- paste(ion_mode, adduct, sep = "::")
  modes <- c(
    "positive::[M+H]+" = "pH",
    "positive::[M+Na]+" = "pNa",
    "positive::[M+NH4]+" = "pNH4",
    "positive::[M+K]+" = "pK",
    "positive::[M+Li]+" = "pLi",
    "positive::[M]+" = "pM",
    "negative::[M-H]-" = "mH",
    "negative::[M+Cl]-" = "mCl",
    "negative::[M+CHO2]-" = "mFA",
    "negative::[M+C2H3O2]-" = "mAc",
    "negative::[M]-" = "mM",
    "negative::[M-Na]-" = "mNa"
  )
  unname(modes[key] %||% NA_character_)
}

annotate_source_ms2_rmassbank <- function(project_root, candidate_match_id, source_spectrum_id) {
  cached <- read_rmassbank_annotation_cache(project_root, candidate_match_id, source_spectrum_id)
  if (!is.null(cached)) return(cached)
  if (!requireNamespace("RMassBank", quietly = TRUE) || !requireNamespace("S4Vectors", quietly = TRUE)) {
    return(list(status = "unavailable", message = "RMassBank is not installed in this R environment.", peaks = data.frame(), summary = NULL))
  }
  conn <- db_connect_project(project_root, read_only = TRUE)
  context <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT c.preferred_name, c.uploaded_name, it.neutral_formula, it.neutral_monoisotopic_mass, it.ion_mode, it.adduct,",
      "s.scan_index, s.precursor_mz, s.precursor_charge, s.precursor_intensity, s.retention_time_min,",
      "s.collision_energy, s.total_ion_current, rf.stored_relative_path",
      "FROM ion_peak_candidate_matches cm",
      "JOIN ion_targets it ON it.id = cm.ion_target_fk",
      "JOIN compounds c ON c.id = it.compound_fk",
      "JOIN peak_ms2_associations a ON a.candidate_match_fk = cm.id",
      "JOIN source_ms2_spectra s ON s.id = a.source_ms2_fk",
      "JOIN raw_files rf ON rf.id = s.raw_file_fk",
      "WHERE cm.candidate_match_id = ? AND s.source_spectrum_id = ?"
    ),
    params = list(candidate_match_id, source_spectrum_id)
  )
  DBI::dbDisconnect(conn)
  if (nrow(context) != 1L) stop("Source MS2 does not belong to the current candidate peak.", call. = FALSE)
  rmb_mode <- rmassbank_mode_for_adduct(context$ion_mode[[1L]], context$adduct[[1L]])
  cache_result <- function(result) {
    write_rmassbank_annotation_cache(project_root, candidate_match_id, source_spectrum_id, result)
    result
  }
  if (is.na(rmb_mode)) {
    return(cache_result(list(
      status = "unsupported_adduct",
      message = paste0("RMassBank pre-annotation does not support adduct", context$adduct[[1L]], "; the raw spectrum can still be compared manually."),
      peaks = extract_source_ms2_peaks(project_root, source_spectrum_id), summary = NULL
    )))
  }
  if (is.null(trim_to_null(context$neutral_formula[[1L]]))) {
    return(cache_result(list(
      status = "missing_formula",
      message = "No neutral formula, so RMassBank will not assign fragment formulas.",
      peaks = extract_source_ms2_peaks(project_root, source_spectrum_id), summary = NULL
    )))
  }
  peaks <- extract_source_ms2_peaks(project_root, source_spectrum_id)
  if (!nrow(peaks)) {
    return(cache_result(list(status = "empty", message = "This Source MS2 has no fragment peaks.", peaks = peaks, summary = NULL)))
  }
  result <- tryCatch({
    ensure_rmassbank_settings()
    polarity <- if (context$ion_mode[[1L]] == "positive") 1L else 0L
    charge <- suppressWarnings(as.integer(context$precursor_charge[[1L]]))
    if (is.na(charge) || charge == 0L) charge <- if (polarity == 1L) 1L else -1L
    precursor_intensity <- context$precursor_intensity[[1L]]
    if (is.na(precursor_intensity)) precursor_intensity <- max(peaks$intensity, na.rm = TRUE)
    child <- methods::new(
      "RmbSpectrum2",
      mz = peaks$mz, intensity = peaks$intensity, peaksCount = as.integer(nrow(peaks)),
      precursorMz = context$precursor_mz[[1L]], precursorCharge = charge,
      precursorIntensity = precursor_intensity, polarity = polarity, msLevel = 2L,
      rawOK = rep(TRUE, nrow(peaks)), good = rep(TRUE, nrow(peaks)),
      low = rep(FALSE, nrow(peaks)), satellite = rep(FALSE, nrow(peaks)),
      rt = context$retention_time_min[[1L]], scanIndex = as.integer(context$scan_index[[1L]]),
      tic = context$total_ion_current[[1L]] %||% sum(peaks$intensity, na.rm = TRUE)
    )
    children <- methods::as(S4Vectors::SimpleList(child), "RmbSpectrum2List")
    parent <- methods::new(
      "Spectrum1", mz = context$precursor_mz[[1L]], intensity = precursor_intensity,
      peaksCount = 1L, msLevel = 1L, polarity = polarity
    )
    spectra_set <- methods::new(
      "RmbSpectraSet", parent = parent, children = children,
      formula = context$neutral_formula[[1L]], id = source_spectrum_id,
      mz = context$neutral_monoisotopic_mass[[1L]], name = context$preferred_name[[1L]],
      mode = rmb_mode, smiles = ""
    )
    analyzed <- suppressWarnings(RMassBank::analyzeMsMs.formula(spectra_set, mode = rmb_mode, detail = TRUE))
    spectrum <- analyzed@children[[1L]]
    annotated <- data.frame(
      mz = spectrum@mz, intensity = spectrum@intensity, formula = spectrum@formula,
      dppm = spectrum@dppm, formula_count = spectrum@formulaCount,
      stringsAsFactors = FALSE
    )
    annotated$formula[is.na(annotated$formula)] <- ""
    matched <- nzchar(annotated$formula) & annotated$formula_count > 0L & is.finite(annotated$dppm)
    best <- annotated[matched, , drop = FALSE]
    if (nrow(best)) {
      best <- best[order(best$mz, abs(best$dppm)), , drop = FALSE]
      best <- best[!duplicated(round(best$mz, 6)), , drop = FALSE]
    }
    peaks$formula <- ""
    peaks$formula_dppm <- NA_real_
    if (nrow(best)) {
      nearest <- vapply(peaks$mz, function(value) which.min(abs(best$mz - value)), integer(1L))
      delta <- abs(peaks$mz - best$mz[nearest])
      use <- delta <= 1e-5
      peaks$formula[use] <- best$formula[nearest[use]]
      peaks$formula_dppm[use] <- best$dppm[nearest[use]]
    }
    explained <- nzchar(peaks$formula)
    list(
      status = "completed", message = NULL, peaks = peaks,
      summary = list(
        total_peaks = nrow(peaks), explained_peaks = sum(explained),
        peak_coverage = 100 * mean(explained),
        intensity_coverage = if (sum(peaks$intensity) > 0) 100 * sum(peaks$intensity[explained]) / sum(peaks$intensity) else 0,
        mode = rmb_mode, adduct = context$adduct[[1L]]
      )
    )
  }, error = function(e) {
    list(status = "failed", message = paste0("RMassBank pre-annotation failed: ", conditionMessage(e)), peaks = peaks, summary = NULL)
  })
  cache_result(result)
}

save_eic_candidate_reviews <- function(project_root, candidate_match_ids, decision,
                                       rejection_reason = NULL, note = NULL, actor = "user") {
  decision <- match.arg(decision, c("accepted", "accepted_ms2_only", "rejected", "undecided"))
  candidate_match_ids <- unique(as.character(candidate_match_ids %||% character()))
  if (!length(candidate_match_ids)) stop("No candidate peaks to save.", call. = FALSE)
  valid_reasons <- unname(eic_review_rejection_reasons())
  if (decision == "rejected") {
    if (is.null(rejection_reason) || !rejection_reason %in% valid_reasons) stop("Choose a reason when rejecting a candidate peak.", call. = FALSE)
  } else rejection_reason <- NULL
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    placeholders <- paste(rep("?", length(candidate_match_ids)), collapse = ",")
    candidates <- DBI::dbGetQuery(
      conn,
      paste0(
        "SELECT cm.id, cm.candidate_match_id, cm.reference_rt_min, cm.ion_target_fk, ",
        "dp.mz, dp.apex_rt_min, dp.rt_min, dp.rt_max FROM ion_peak_candidate_matches cm ",
        "JOIN detected_chrom_peaks dp ON dp.id = cm.detected_peak_fk ",
        "WHERE cm.candidate_match_id IN (", placeholders, ")"
      ),
      params = as.list(candidate_match_ids)
    )
    missing <- setdiff(candidate_match_ids, candidates$candidate_match_id)
    if (length(missing)) stop("Cannot find candidate peak: ", paste(missing, collapse = ", "), call. = FALSE)
    for (i in seq_len(nrow(candidates))) {
      existing <- DBI::dbGetQuery(conn, "SELECT id FROM eic_candidate_reviews WHERE candidate_match_fk = ?", params = list(candidates$id[[i]]))
      if (nrow(existing)) {
        DBI::dbExecute(
          conn,
          paste(
            "UPDATE eic_candidate_reviews SET decision = ?, rejection_reason = ?, review_note = ?,",
            "observed_rt_min = ?, observed_peak_rt_min = ?, observed_peak_rt_max = ?, observed_mz = ?,",
            "reference_rt_at_review = ?, reviewed_by = ?, reviewed_at = ?, updated_at = ? WHERE id = ?"
          ),
          params = list(
            decision, db_text(rejection_reason), db_text(note), candidates$apex_rt_min[[i]],
            candidates$rt_min[[i]], candidates$rt_max[[i]], candidates$mz[[i]],
            candidates$reference_rt_min[[i]], actor, now, now, existing$id[[1L]]
          )
        )
      } else {
        DBI::dbExecute(
          conn,
          paste(
            "INSERT INTO eic_candidate_reviews(",
            "eic_review_id, candidate_match_fk, decision, rejection_reason, review_note,",
            "observed_rt_min, observed_peak_rt_min, observed_peak_rt_max, observed_mz,",
            "reference_rt_at_review, reviewed_by, reviewed_at, created_at, updated_at)",
            "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
          ),
          params = list(
            next_public_id(conn, "EIC_CANDIDATE_REVIEW"), candidates$id[[i]], decision,
            db_text(rejection_reason), db_text(note), candidates$apex_rt_min[[i]], candidates$rt_min[[i]],
            candidates$rt_max[[i]], candidates$mz[[i]], candidates$reference_rt_min[[i]], actor, now, now, now
          )
        )
      }
    }
    for (target_fk in unique(candidates$ion_target_fk)) {
      counts <- DBI::dbGetQuery(
        conn,
        paste(
          "SELECT COUNT(DISTINCT cm.id) AS total,",
          "COUNT(DISTINCT CASE WHEN cr.decision IN ('accepted', 'accepted_ms2_only') THEN cm.id END) AS accepted,",
          "COUNT(DISTINCT CASE WHEN cr.decision = 'rejected' THEN cm.id END) AS rejected,",
          "COUNT(DISTINCT CASE WHEN cr.decision = 'rejected' AND cr.rejection_reason = 'not_selected' THEN cm.id END) AS not_selected",
          "FROM ion_peak_candidate_matches cm",
          "JOIN raw_processing_runs r ON r.id = cm.processing_run_fk AND r.is_current = 1",
          "JOIN peak_ms2_associations a ON a.candidate_match_fk = cm.id",
          "LEFT JOIN eic_candidate_reviews cr ON cr.candidate_match_fk = cm.id",
          "WHERE cm.ion_target_fk = ?"
        ),
        params = list(target_fk)
      )
      accepted_count <- counts$accepted[[1L]] %||% 0L
      rejected_count <- counts$rejected[[1L]] %||% 0L
      not_selected_count <- counts$not_selected[[1L]] %||% 0L
      status <- if (accepted_count > 0L) "accepted" else if (rejected_count == counts$total[[1L]]) {
        if (not_selected_count == counts$total[[1L]]) "not_selected" else "not_detected"
      } else "needs_review"
      upsert_ion_target_review(conn, target_fk, status, NULL, actor, now)
    }
    db_insert_audit(conn, "eic_candidate_review_saved", "ion_peak_candidate", paste(candidate_match_ids, collapse = ","),
                    list(decision = decision, rejection_reason = rejection_reason, note = note), actor)
  })
  invisible(candidate_match_ids)
}

accept_recommended_eic_candidates <- function(project_root, candidates, actor = "user") {
  if (is.null(candidates) || !nrow(candidates)) stop("This compound has no candidate peak with MS2 evidence.", call. = FALSE)
  if (!"recommended" %in% names(candidates)) stop("This candidate peak has not finished EIC/MS2 recommendation scoring.", call. = FALSE)
  recommended <- candidates$candidate_match_id[!is.na(candidates$recommended) & candidates$recommended]
  if (!length(recommended)) stop("No recommended candidate meets the combined EIC peak-quality, signal, and MS2 explanation thresholds.", call. = FALSE)
  alternatives <- setdiff(candidates$candidate_match_id, recommended)
  save_eic_candidate_reviews(
    project_root, recommended, "accepted",
    note = "Accept recommended candidates that pass combined EIC peak quality, signal, and MS2 explanation", actor = actor
  )
  if (length(alternatives)) {
    save_eic_candidate_reviews(
      project_root, alternatives, "rejected", rejection_reason = "not_selected",
      note = "Accepting recommended candidates marks the rest of the same Ion Target as not selected", actor = actor
    )
  }
  list(accepted = length(recommended), rejected = length(alternatives))
}

finish_eic_target_review <- function(project_root, ion_target_id, accepted_ids = character(),
                                     ms2_only_ids = character(), explicit_rejections = character(),
                                     actor = "user", require_ms2 = FALSE) {
  rows <- eic_review_candidates(project_root, ion_target_id)
  if (isTRUE(require_ms2) && nrow(rows)) rows <- rows[rows$ms2_count > 0L, , drop = FALSE]
  if (!nrow(rows)) {
    return(list(accepted = 0L, accepted_ms2_only = 0L, rejected = 0L, not_selected = 0L, no_candidate = TRUE))
  }
  all_ids <- rows$candidate_match_id
  accepted_ids <- intersect(as.character(accepted_ids %||% character()), all_ids)
  ms2_only_ids <- setdiff(intersect(as.character(ms2_only_ids %||% character()), all_ids), accepted_ids)
  explicit_rejections <- explicit_rejections %||% character()
  if (length(explicit_rejections) && is.null(names(explicit_rejections))) {
    stop("Explicitly rejected candidates must include a candidate ID and a rejection reason.", call. = FALSE)
  }
  explicit_rejections <- explicit_rejections[names(explicit_rejections) %in% all_ids]
  if (length(explicit_rejections) && any(!unname(explicit_rejections) %in% unname(eic_review_rejection_reasons()))) {
    stop("Choose a valid reason when explicitly rejecting a candidate peak.", call. = FALSE)
  }
  kept <- union(accepted_ids, ms2_only_ids)
  overlap <- intersect(kept, names(explicit_rejections))
  if (length(overlap)) explicit_rejections <- explicit_rejections[setdiff(names(explicit_rejections), overlap)]
  if (length(accepted_ids)) save_eic_candidate_reviews(project_root, accepted_ids, "accepted", actor = actor)
  if (length(ms2_only_ids)) save_eic_candidate_reviews(project_root, ms2_only_ids, "accepted_ms2_only", actor = actor)
  if (length(explicit_rejections)) {
    for (reason in unique(unname(explicit_rejections))) {
      ids <- names(explicit_rejections)[unname(explicit_rejections) == reason]
      save_eic_candidate_reviews(project_root, ids, "rejected", rejection_reason = reason, actor = actor)
    }
  }
  handled <- union(kept, names(explicit_rejections))
  remaining <- setdiff(all_ids, handled)
  if (length(remaining)) {
    save_eic_candidate_reviews(
      project_root, remaining, "rejected", rejection_reason = "not_selected",
      note = "Automatically marked as not selected when finishing an Ion Target", actor = actor
    )
  }
  list(
    accepted = length(accepted_ids), accepted_ms2_only = length(ms2_only_ids),
    rejected = length(explicit_rejections), not_selected = length(remaining), no_candidate = FALSE
  )
}

finish_eic_compound_review <- function(project_root, ion_mode, compound_id, actor = "user") {
  targets <- eic_review_target_summary(project_root, ion_mode, compound_id = compound_id)
  if (!nrow(targets)) stop("No Ion Target for this Compound in the current mode.", call. = FALSE)
  accepted <- rejected <- not_selected <- 0L
  for (ion_target_id in targets$ion_target_id) {
    rows <- eic_review_candidates(project_root, ion_target_id)
    if (nrow(rows)) rows <- rows[rows$ms2_count > 0L, , drop = FALSE]
    if (!nrow(rows)) next
    unresolved <- rows$candidate_match_id[rows$decision == "undecided"]
    if (!length(unresolved)) next
    save_eic_candidate_reviews(
      project_root, unresolved, "rejected", rejection_reason = "not_selected",
      note = "Automatically marked as not committed this time when finishing Compound review", actor = actor
    )
    not_selected <- not_selected + length(unresolved)
  }
  list(accepted = accepted, rejected = rejected, not_selected = not_selected)
}

finish_eic_compound_review_all_modes <- function(project_root, compound_id, actor = "user") {
  targets <- do.call(rbind, lapply(c("positive", "negative"), function(mode) {
    eic_review_target_summary(project_root, mode, compound_id = compound_id)
  }))
  if (!nrow(targets)) stop("No Ion Target for this Compound.", call. = FALSE)
  accepted <- rejected <- not_selected <- 0L
  for (ion_target_id in targets$ion_target_id) {
    rows <- eic_review_candidates(project_root, ion_target_id)
    if (nrow(rows)) rows <- rows[rows$ms2_count > 0L, , drop = FALSE]
    if (!nrow(rows)) next
    unresolved <- rows$candidate_match_id[rows$decision == "undecided"]
    if (!length(unresolved)) next
    save_eic_candidate_reviews(
      project_root, unresolved, "rejected", rejection_reason = "not_selected",
      note = "Automatically marked as not committed this time when finishing cross-mode Compound review", actor = actor
    )
    not_selected <- not_selected + length(unresolved)
  }
  list(accepted = accepted, rejected = rejected, not_selected = not_selected)
}

upsert_ion_target_review <- function(conn, ion_target_fk, status, note, actor, now = utc_now()) {
  existing <- DBI::dbGetQuery(conn, "SELECT id FROM ion_target_reviews WHERE ion_target_fk = ?", params = list(ion_target_fk))
  if (nrow(existing)) {
    DBI::dbExecute(
      conn,
      "UPDATE ion_target_reviews SET status = ?, review_note = ?, reviewed_by = ?, reviewed_at = ?, updated_at = ? WHERE id = ?",
      params = list(status, db_text(note), actor, now, now, existing$id[[1L]])
    )
  } else {
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO ion_target_reviews(ion_target_review_id, ion_target_fk, status, review_note,",
        "reviewed_by, reviewed_at, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
      ),
      params = list(next_public_id(conn, "ION_TARGET_REVIEW"), ion_target_fk, status, db_text(note), actor, now, now, now)
    )
  }
}

save_ion_target_review_status <- function(project_root, ion_target_id, status, note = NULL, actor = "user") {
  status <- match.arg(status, c("not_detected", "not_measured", "not_selected", "blocked", "needs_review"))
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  target <- DBI::dbGetQuery(conn, "SELECT id FROM ion_targets WHERE ion_target_id = ? AND deleted_at IS NULL", params = list(ion_target_id))
  if (nrow(target) != 1L) stop("Cannot find the Ion Target.", call. = FALSE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    upsert_ion_target_review(conn, target$id[[1L]], status, note, actor, now)
    db_insert_audit(conn, "ion_target_review_status_saved", "ion_target", ion_target_id, list(status = status, note = note), actor)
  })
  invisible(ion_target_id)
}

eic_review_status_label <- function(status) {
  labels <- c(
    needs_review = "In review", partially_accepted = "Partially accepted, still in review", accepted = "Accepted", no_candidate = "No candidate peaks",
    no_ms2_candidate = "Matched peaks, but no MS2 candidate",
    not_detected = "Not detected", not_measured = "Not measured", not_selected = "Not committed this time", blocked = "Blocked"
  )
  unname(labels[status] %||% status)
}
