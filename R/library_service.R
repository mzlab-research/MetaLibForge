review_ms2_processing_run <- function(project_root, ms2_processing_run_id, decision,
                                      note = NULL, actor = "user") {
  decision <- match.arg(decision, c("approved", "excluded", "pending"))
  conn <- db_connect_project(project_root)
  on.exit({
    if (DBI::dbIsValid(conn)) DBI::dbDisconnect(conn)
  }, add = TRUE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    run <- DBI::dbGetQuery(
      conn,
      paste(
        "SELECT r.id, r.status, r.is_current, r.selected_processed_spectrum_fk, r.review_status,",
        "cm.candidate_match_id, le.library_entry_id FROM ms2_processing_runs r",
        "JOIN ion_peak_candidate_matches cm ON cm.id = r.candidate_match_fk",
        "LEFT JOIN library_entries le ON le.status = 'active' AND le.deleted_at IS NULL AND (",
        "le.processing_run_fk = r.id OR EXISTS (SELECT 1 FROM library_entry_sources s WHERE s.library_entry_fk = le.id AND s.processing_run_fk = r.id))",
        "WHERE r.ms2_processing_run_id = ?"
      ),
      params = list(ms2_processing_run_id)
    )
    if (nrow(run) != 1L) stop("Cannot find the MS2 Processing run.", call. = FALSE)
    if (!is.na(run$library_entry_id[[1L]]) && decision != "approved") {
      stop("This processing result is already committed; to withdraw it, use versioned withdrawal in Library rather than changing processing review status alone.", call. = FALSE)
    }
    if (decision == "approved") {
      if (run$status[[1L]] != "completed" || is.na(run$selected_processed_spectrum_fk[[1L]])) {
        stop("Only a run that has finished and produced a final spectrum can be approved.", call. = FALSE)
      }
      if (run$is_current[[1L]] != 1L) stop("This run was replaced by a newer result; approve the current run.", call. = FALSE)
    }
    DBI::dbExecute(
      conn,
      "UPDATE ms2_processing_runs SET review_status = ?, review_note = ?, reviewed_by = ?, reviewed_at = ?, updated_at = ? WHERE id = ?",
      params = list(decision, db_text(note), actor, now, now, run$id[[1L]])
    )
    db_insert_audit(
      conn, paste0("ms2_processing_", decision), "ms2_processing_run", ms2_processing_run_id,
      list(candidate_match_id = run$candidate_match_id[[1L]], note = trim_to_null(note)), actor
    )
  })
  if (identical(decision, "approved")) {
    if (DBI::dbIsValid(conn)) DBI::dbDisconnect(conn)
    commit_library_entry(project_root, ms2_processing_run_id, note, actor)
  }
  invisible(ms2_processing_run_id)
}

approve_completed_ms2_processing <- function(project_root, ion_mode, note = NULL, actor = "user") {
  units <- ms2_processing_units(project_root, ion_mode)
  if (!nrow(units)) return(list(approved = 0L, skipped = 0L, failed = 0L, errors = character()))
  completed <- !is.na(units$processing_status) & units$processing_status == "completed" &
    !is.na(units$ms2_processing_run_id) & nzchar(units$ms2_processing_run_id)
  waiting <- is.na(units$processing_review_status) | units$processing_review_status == "pending"
  retry <- !is.na(units$processing_review_status) & units$processing_review_status == "approved" &
    is.na(units$library_entry_id)
  pending <- completed & (waiting | retry)
  skipped <- as.integer(sum(!pending))
  approved <- 0L
  failed <- 0L
  errors <- character()
  for (i in which(pending)) {
    tryCatch({
      review_ms2_processing_run(project_root, units$ms2_processing_run_id[[i]], "approved", note, actor)
      approved <- approved + 1L
    }, error = function(e) {
      failed <<- failed + 1L
      errors <<- c(errors, paste0(units$candidate_match_id[[i]], ": ", conditionMessage(e)))
    })
  }
  list(approved = approved, skipped = skipped, failed = failed, errors = errors)
}

commit_library_entry <- function(project_root, ms2_processing_run_id, note = NULL, actor = "user") {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  entry_id <- NULL
  spectrum_id <- NULL
  DBI::dbWithTransaction(conn, {
    row <- DBI::dbGetQuery(
      conn,
      paste(
        "SELECT r.id AS processing_run_fk, r.parameter_json, r.source_spectrum_count, r.review_status, r.status AS run_status, r.is_current,",
        "r.selected_processed_spectrum_fk, cm.id AS candidate_match_fk, cm.reference_rt_min,",
        "dp.mz AS observed_precursor_mz, dp.apex_rt_min AS observed_rt_min,",
        "it.id AS ion_target_fk, it.ion_mode, it.adduct, it.charge, it.theoretical_mz, it.compound_fk,",
        "ps.spectrum_type, ps.precursor_mz, ps.collision_energy, ps.retention_time_min, ps.retained_peak_count,",
        "ps.retained_tic_proportion, ps.mean_similarity, ps.mass_correction_ppm, ps.qc_status",
        "FROM ms2_processing_runs r",
        "JOIN ion_peak_candidate_matches cm ON cm.id = r.candidate_match_fk",
        "JOIN detected_chrom_peaks dp ON dp.id = cm.detected_peak_fk",
        "JOIN ion_targets it ON it.id = cm.ion_target_fk",
        "JOIN processed_ms2_spectra ps ON ps.id = r.selected_processed_spectrum_fk",
        "WHERE r.ms2_processing_run_id = ?"
      ),
      params = list(ms2_processing_run_id)
    )
    if (nrow(row) != 1L) stop("Cannot find a processing result that can be committed.", call. = FALSE)
    if (row$run_status[[1L]] != "completed" || row$review_status[[1L]] != "approved") {
      stop("Processing results must be finished and approved before they can be committed.", call. = FALSE)
    }
    if (row$is_current[[1L]] != 1L) stop("This processing result is no longer the current version.", call. = FALSE)
    group <- DBI::dbGetQuery(
      conn,
      paste(
        "SELECT r.id AS processing_run_fk, r.ms2_processing_run_id, r.parameter_json, r.source_spectrum_count,",
        "r.selected_processed_spectrum_fk, cm.id AS candidate_match_fk, cm.reference_rt_min,",
        "dp.mz AS observed_precursor_mz, dp.apex_rt_min AS observed_rt_min, cr.decision,",
        "ps.spectrum_type, ps.precursor_mz, ps.collision_energy, ps.retention_time_min, ps.retained_peak_count,",
        "ps.retained_tic_proportion, ps.mean_similarity, ps.mass_correction_ppm, ps.qc_status",
        "FROM ms2_processing_runs r",
        "JOIN ion_peak_candidate_matches cm ON cm.id = r.candidate_match_fk",
        "JOIN detected_chrom_peaks dp ON dp.id = cm.detected_peak_fk",
        "JOIN ion_targets it ON it.id = cm.ion_target_fk",
        "JOIN processed_ms2_spectra ps ON ps.id = r.selected_processed_spectrum_fk",
        "LEFT JOIN eic_candidate_reviews cr ON cr.candidate_match_fk = cm.id",
        "WHERE r.is_current = 1 AND r.status = 'completed' AND r.review_status = 'approved'",
        "AND it.compound_fk = ? AND it.ion_mode = ? AND it.adduct = ?",
        "ORDER BY ps.collision_energy, r.id"
      ),
      params = list(row$compound_fk[[1L]], row$ion_mode[[1L]], row$adduct[[1L]])
    )
    existing <- DBI::dbGetQuery(
      conn,
      paste(
        "SELECT id, library_entry_id, processing_run_fk FROM library_entries",
        "WHERE compound_fk = ? AND ion_mode = ? AND adduct = ? AND status = 'active' AND deleted_at IS NULL",
        "ORDER BY id DESC"
      ),
      params = list(row$compound_fk[[1L]], row$ion_mode[[1L]], row$adduct[[1L]])
    )
    existing_sources <- integer()
    if (nrow(existing) == 1L) {
      existing_sources <- DBI::dbGetQuery(
        conn, "SELECT processing_run_fk FROM library_entry_sources WHERE library_entry_fk = ?",
        params = list(existing$id[[1L]])
      )$processing_run_fk
      if (!length(existing_sources)) existing_sources <- existing$processing_run_fk[[1L]]
    }
    same_sources <- nrow(existing) == 1L && setequal(as.integer(existing_sources), as.integer(group$processing_run_fk))
    if (same_sources) {
      entry_id <- existing$library_entry_id[[1L]]
      spectra <- DBI::dbGetQuery(
        conn, "SELECT library_spectrum_id, collision_energy FROM library_spectra WHERE library_entry_fk = ?",
        params = list(existing$id[[1L]])
      )
      spectrum_id <- library_spectrum_id_for_energy(spectra, row$collision_energy[[1L]])
    } else {
      if (nrow(existing)) {
        placeholders <- paste(rep("?", nrow(existing)), collapse = ",")
        DBI::dbExecute(
          conn,
          paste0("UPDATE library_entries SET status = 'superseded', updated_at = ? WHERE id IN (", placeholders, ")"),
          params = c(list(now), as.list(existing$id))
        )
      }
      unified_rt <- lookup_current_unified_rt(conn, row$compound_fk[[1L]], row$ion_mode[[1L]])
      observed_rt <- library_commit_observed_rt(unified_rt, group$observed_rt_min, group$decision)
      entry_id <- next_public_id(conn, "LIBRARY_ENTRY")
      DBI::dbExecute(
        conn,
        paste(
          "INSERT INTO library_entries(library_entry_id, project_fk, compound_fk, ion_target_fk, candidate_match_fk, processing_run_fk,",
          "ion_mode, adduct, charge, theoretical_mz, observed_precursor_mz, reference_rt_min, observed_rt_min, unified_rt_min, status,",
          "committed_by, committed_at, commit_note, created_at, updated_at)",
          "VALUES (?, 1, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 'active', ?, ?, ?, ?, ?)"
        ),
        params = list(
          entry_id, row$compound_fk[[1L]], row$ion_target_fk[[1L]], row$candidate_match_fk[[1L]], row$processing_run_fk[[1L]],
          row$ion_mode[[1L]], row$adduct[[1L]], row$charge[[1L]], row$theoretical_mz[[1L]], row$observed_precursor_mz[[1L]],
          row$reference_rt_min[[1L]], observed_rt, unified_rt, actor, now, db_text(note), now, now
        )
      )
      entry_fk <- DBI::dbGetQuery(conn, "SELECT id FROM library_entries WHERE library_entry_id = ?", params = list(entry_id))$id[[1L]]
      for (i in seq_len(nrow(group))) {
        DBI::dbExecute(
          conn,
          "INSERT INTO library_entry_sources(library_entry_fk, processing_run_fk, candidate_match_fk, collision_energy, created_at) VALUES (?, ?, ?, ?, ?)",
          params = list(entry_fk, group$processing_run_fk[[i]], group$candidate_match_fk[[i]], group$collision_energy[[i]], now)
        )
      }
      group$energy_key <- ifelse(is.finite(group$collision_energy), round(group$collision_energy, 4), -1)
      spectrum_ids <- character()
      for (key in unique(group$energy_key)) {
        sub <- group[group$energy_key == key, , drop = FALSE]
        inserted <- insert_library_group_spectrum(conn, entry_fk, sub, observed_rt, now)
        spectrum_ids <- c(spectrum_ids, inserted)
        names(spectrum_ids)[length(spectrum_ids)] <- as.character(key)
      }
      trigger_key <- if (is.finite(row$collision_energy[[1L]])) as.character(round(row$collision_energy[[1L]], 4)) else "-1"
      spectrum_id <- if (trigger_key %in% names(spectrum_ids)) unname(spectrum_ids[[trigger_key]]) else unname(spectrum_ids[[1L]])
      db_insert_audit(
        conn, "library_entry_committed", "library_entry", entry_id,
        list(ms2_processing_run_id = ms2_processing_run_id, library_spectrum_id = spectrum_id, source_count = nrow(group)), actor
      )
    }
  })
  list(library_entry_id = entry_id, library_spectrum_id = spectrum_id)
}

library_commit_observed_rt <- function(unified_rt, observed_rt_min, decisions) {
  if (length(unified_rt) && is.finite(unified_rt[[1L]])) return(as.numeric(unified_rt[[1L]]))
  keep <- as.character(decisions) == "accepted"
  values <- as.numeric(observed_rt_min)[keep]
  values <- values[is.finite(values)]
  if (!length(values)) return(NA_real_)
  mean(values)
}

library_spectrum_id_for_energy <- function(spectra, collision_energy) {
  if (!nrow(spectra)) return(NA_character_)
  if (!is.finite(collision_energy)) return(spectra$library_spectrum_id[[1L]])
  idx <- which(is.finite(spectra$collision_energy) & abs(spectra$collision_energy - collision_energy) < 1e-6)
  if (length(idx)) spectra$library_spectrum_id[[idx[[1L]]]] else spectra$library_spectrum_id[[1L]]
}

insert_library_group_spectrum <- function(conn, entry_fk, sub, retention_time_min, now) {
  if (nrow(sub) == 1L) {
    peaks <- DBI::dbGetQuery(
      conn,
      paste(
        "SELECT peak_index, processed_mz AS mz, processed_intensity AS intensity, fragment_formula, formula_error_ppm",
        "FROM processed_ms2_peaks WHERE processed_spectrum_fk = ? AND kept = 1 ORDER BY processed_mz"
      ),
      params = list(sub$selected_processed_spectrum_fk[[1L]])
    )
    if (!nrow(peaks)) stop("The final spectrum has no retained peaks and cannot be committed.", call. = FALSE)
    spectrum_id <- next_public_id(conn, "LIBRARY_SPECTRUM")
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO library_spectra(library_spectrum_id, library_entry_fk, processed_spectrum_fk, spectrum_type, precursor_mz,",
        "collision_energy, retention_time_min, peak_count, retained_tic_proportion, mean_similarity, mass_correction_ppm,",
        "qc_status, parameter_json, source_spectrum_count, created_at)",
        "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
      ),
      params = list(
        spectrum_id, entry_fk, sub$selected_processed_spectrum_fk[[1L]], sub$spectrum_type[[1L]], sub$precursor_mz[[1L]],
        sub$collision_energy[[1L]], retention_time_min, nrow(peaks),
        sub$retained_tic_proportion[[1L]], sub$mean_similarity[[1L]], sub$mass_correction_ppm[[1L]],
        sub$qc_status[[1L]], sub$parameter_json[[1L]], sub$source_spectrum_count[[1L]], now
      )
    )
  } else {
    cleaned <- lapply(seq_len(nrow(sub)), function(i) {
      peaks <- DBI::dbGetQuery(
        conn,
        "SELECT kept, processed_mz, processed_intensity FROM processed_ms2_peaks WHERE processed_spectrum_fk = ? AND kept = 1 ORDER BY processed_mz",
        params = list(sub$selected_processed_spectrum_fk[[i]])
      )
      list(peaks = peaks, summary = list(qc_status = "pass"))
    })
    consensus <- build_ms2_consensus(cleaned, 0.01, 0.5)
    if (!nrow(consensus)) stop("Cannot build a consensus spectrum at the same collision energy.", call. = FALSE)
    peaks <- data.frame(
      peak_index = seq_len(nrow(consensus)),
      mz = consensus$mz,
      intensity = consensus$intensity,
      fragment_formula = NA_character_,
      formula_error_ppm = NA_real_,
      stringsAsFactors = FALSE
    )
    spectrum_id <- next_public_id(conn, "LIBRARY_SPECTRUM")
    qc <- if (any(sub$qc_status == "warning")) "warning" else "pass"
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO library_spectra(library_spectrum_id, library_entry_fk, processed_spectrum_fk, spectrum_type, precursor_mz,",
        "collision_energy, retention_time_min, peak_count, retained_tic_proportion, mean_similarity, mass_correction_ppm,",
        "qc_status, parameter_json, source_spectrum_count, created_at)",
        "VALUES (?, ?, NULL, 'consensus', ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
      ),
      params = list(
        spectrum_id, entry_fk, mean(sub$precursor_mz), sub$collision_energy[[1L]], retention_time_min, nrow(peaks),
        mean(sub$retained_tic_proportion, na.rm = TRUE), mean(sub$mean_similarity, na.rm = TRUE),
        mean(sub$mass_correction_ppm, na.rm = TRUE), qc, sub$parameter_json[[1L]],
        sum(sub$source_spectrum_count), now
      )
    )
  }
  spectrum_fk <- DBI::dbGetQuery(conn, "SELECT id FROM library_spectra WHERE library_spectrum_id = ?", params = list(spectrum_id))$id[[1L]]
  maximum <- max(peaks$intensity, na.rm = TRUE)
  peaks$relative_intensity <- if (is.finite(maximum) && maximum > 0) 100 * peaks$intensity / maximum else 0
  peaks$library_spectrum_fk <- spectrum_fk
  peaks$created_at <- now
  DBI::dbAppendTable(
    conn, "library_spectrum_peaks",
    peaks[, c("library_spectrum_fk", "peak_index", "mz", "intensity", "relative_intensity", "fragment_formula", "formula_error_ppm", "created_at")]
  )
  spectrum_id
}

library_pending_review <- function(project_root) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT r.ms2_processing_run_id, r.review_status, r.review_note, r.reviewed_by, r.reviewed_at,",
      "c.compound_id, c.preferred_name, c.uploaded_name, c.molecular_formula, it.ion_mode, it.adduct, it.theoretical_mz,",
      "dp.mz AS observed_precursor_mz, dp.apex_rt_min AS observed_rt_min, cm.reference_rt_min,",
      "r.source_spectrum_count, r.qualified_spectrum_count, r.excluded_spectrum_count, r.output_type,",
      "ps.processed_spectrum_id, ps.collision_energy, ps.retained_peak_count, ps.retained_tic_proportion, ps.mean_similarity,",
      "ps.mass_correction_ppm, ps.qc_status, ps.qc_message, rf.sample_name, le.library_entry_id",
      "FROM ms2_processing_runs r",
      "JOIN ion_peak_candidate_matches cm ON cm.id = r.candidate_match_fk",
      "JOIN detected_chrom_peaks dp ON dp.id = cm.detected_peak_fk",
      "JOIN ion_targets it ON it.id = cm.ion_target_fk",
      "JOIN compounds c ON c.id = it.compound_fk",
      "JOIN processed_ms2_spectra ps ON ps.id = r.selected_processed_spectrum_fk",
      "LEFT JOIN raw_processing_runs rr ON rr.id = cm.processing_run_fk",
      "LEFT JOIN raw_files rf ON rf.id = rr.raw_file_fk",
      "LEFT JOIN library_entries le ON le.status = 'active' AND le.deleted_at IS NULL AND (",
      "le.processing_run_fk = r.id OR EXISTS (SELECT 1 FROM library_entry_sources s WHERE s.library_entry_fk = le.id AND s.processing_run_fk = r.id))",
      "WHERE r.is_current = 1 AND r.status = 'completed'",
      "ORDER BY CASE r.review_status WHEN 'approved' THEN 1 WHEN 'pending' THEN 2 ELSE 3 END, c.preferred_name COLLATE NOCASE"
    )
  )
}

library_compound_coverage <- function(project_root) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  rows <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT c.compound_id, c.preferred_name, c.uploaded_name, c.molecular_formula, c.monoisotopic_mass, c.cas_id, c.pubchem_cid,",
      "c.inchikey, c.superclass, c.class, c.subclass,",
      "COUNT(DISTINCT it.id) AS ion_target_count,",
      "COUNT(DISTINCT map.id) AS raw_mapping_count,",
      "COUNT(DISTINCT cm.id) AS candidate_count,",
      "COUNT(DISTINCT CASE WHEN cr.decision IN ('accepted', 'accepted_ms2_only') THEN cm.id END) AS accepted_candidate_count,",
      "COUNT(DISTINCT CASE WHEN cr.decision IN ('accepted', 'accepted_ms2_only') AND a.id IS NOT NULL THEN cm.id END) AS accepted_with_ms2_count,",
      "COUNT(DISTINCT CASE WHEN r.status = 'completed' AND r.is_current = 1 THEN r.id END) AS processed_count,",
      "COUNT(DISTINCT CASE WHEN r.review_status = 'excluded' AND r.is_current = 1 THEN r.id END) AS excluded_processing_count,",
      "COUNT(DISTINCT CASE WHEN r.review_status = 'approved' AND r.is_current = 1 THEN r.id END) AS approved_processing_count,",
      "COUNT(DISTINCT CASE WHEN le.status = 'active' AND le.deleted_at IS NULL THEN le.id END) AS library_entry_count,",
      "COUNT(DISTINCT CASE WHEN le.status = 'active' AND le.deleted_at IS NULL THEN ls.id END) AS library_spectrum_count,",
      "GROUP_CONCAT(DISTINCT CASE WHEN le.status = 'active' THEN le.ion_mode END) AS library_modes,",
      "GROUP_CONCAT(DISTINCT CASE WHEN le.status = 'active' THEN le.adduct END) AS library_adducts",
      "FROM compounds c",
      "LEFT JOIN ion_targets it ON it.compound_fk = c.id AND it.deleted_at IS NULL",
      "LEFT JOIN raw_file_compound_mappings map ON map.compound_fk = c.id AND map.deleted_at IS NULL",
      "LEFT JOIN ion_peak_candidate_matches cm ON cm.ion_target_fk = it.id",
      "LEFT JOIN eic_candidate_reviews cr ON cr.candidate_match_fk = cm.id",
      "LEFT JOIN peak_ms2_associations a ON a.candidate_match_fk = cm.id",
      "LEFT JOIN ms2_processing_runs r ON r.candidate_match_fk = cm.id",
      "LEFT JOIN library_entries le ON le.compound_fk = c.id",
      "LEFT JOIN library_spectra ls ON ls.library_entry_fk = le.id",
      "WHERE c.deleted_at IS NULL AND c.review_status = 'approved'",
      "GROUP BY c.id ORDER BY c.preferred_name COLLATE NOCASE"
    )
  )
  if (!nrow(rows)) return(rows)
  rows$coverage_status <- vapply(seq_len(nrow(rows)), function(i) {
      if (rows$library_entry_count[[i]] > 0) "in_library" else
      if (rows$approved_processing_count[[i]] > 0) "approved_pending_commit" else
      if (rows$excluded_processing_count[[i]] > 0) "processing_excluded" else
      if (rows$processed_count[[i]] > 0) "processed_pending_review" else
      if (rows$accepted_with_ms2_count[[i]] > 0) "accepted_ms2_not_processed" else
      if (rows$accepted_candidate_count[[i]] > 0) "accepted_eic_without_ms2" else
      if (rows$candidate_count[[i]] > 0) "eic_candidate_not_accepted" else
      if (rows$raw_mapping_count[[i]] == 0 && rows$ion_target_count[[i]] > 0) "no_raw_mapping" else
      if (rows$ion_target_count[[i]] > 0) "no_eic_found" else "no_ion_target"
  }, character(1L))
  rows
}

library_entries <- function(project_root, compound_id = NULL) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  sql <- paste(
    "SELECT le.library_entry_id, c.compound_id, c.preferred_name, c.uploaded_name, c.molecular_formula, c.monoisotopic_mass,",
    "c.cas_id, c.pubchem_cid, c.inchikey, c.superclass, c.class, c.subclass,",
    "le.ion_mode, le.adduct, le.charge, le.theoretical_mz, le.observed_precursor_mz,",
    "le.reference_rt_min, le.observed_rt_min, le.unified_rt_min, le.committed_by, le.committed_at, le.commit_note,",
    "ls.library_spectrum_id, ls.spectrum_type, ls.collision_energy, ls.peak_count, ls.retained_tic_proportion,",
    "ls.mean_similarity, ls.mass_correction_ppm, ls.qc_status, ls.source_spectrum_count",
    "FROM library_entries le JOIN compounds c ON c.id = le.compound_fk",
    "JOIN library_spectra ls ON ls.library_entry_fk = le.id",
    "WHERE le.status = 'active' AND le.deleted_at IS NULL"
  )
  params <- list()
  if (!is.null(compound_id)) {
    sql <- paste(sql, "AND c.compound_id = ?")
    params <- list(compound_id)
  }
  sql <- paste(sql, "ORDER BY c.preferred_name COLLATE NOCASE, le.ion_mode, le.adduct")
  if (length(params)) DBI::dbGetQuery(conn, sql, params = params) else DBI::dbGetQuery(conn, sql)
}

library_spectrum_peaks <- function(project_root, library_spectrum_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT p.peak_index, p.mz, p.intensity, p.relative_intensity, p.fragment_formula, p.formula_error_ppm",
      "FROM library_spectrum_peaks p JOIN library_spectra s ON s.id = p.library_spectrum_fk",
      "WHERE s.library_spectrum_id = ? ORDER BY p.mz"
    ),
    params = list(library_spectrum_id)
  )
}

library_entry_rt <- function(row) {
  rt <- if ("unified_rt_min" %in% names(row)) row$unified_rt_min[[1L]] else NA_real_
  if (!is.finite(rt)) rt <- row$observed_rt_min[[1L]]
  rt
}

library_ion_target_counts <- function(project_root) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  rows <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT it.ion_mode, COUNT(*) AS n",
      "FROM ion_targets it",
      "JOIN compounds c ON c.id = it.compound_fk",
      "WHERE c.deleted_at IS NULL AND c.review_status = 'approved'",
      "AND it.status != 'excluded' AND it.deleted_at IS NULL",
      "GROUP BY it.ion_mode"
    )
  )
  counts <- if (!nrow(rows)) integer() else stats::setNames(as.integer(rows$n), rows$ion_mode)
  positive <- if ("positive" %in% names(counts)) unname(counts[["positive"]]) else 0L
  negative <- if ("negative" %in% names(counts)) unname(counts[["negative"]]) else 0L
  list(
    ion_targets = as.integer(positive + negative),
    positive_ion_targets = as.integer(positive),
    negative_ion_targets = as.integer(negative)
  )
}

library_summary <- function(project_root) {
  coverage <- library_compound_coverage(project_root)
  entries <- library_entries(project_root)
  entry_ids <- if (!nrow(entries)) character() else unique(entries$library_entry_id)
  ion_counts <- library_ion_target_counts(project_root)
  list(
    compounds = nrow(coverage),
    compounds_in_library = sum(coverage$library_entry_count > 0),
    compounds_without_library_spectrum = sum(coverage$library_entry_count == 0),
    ion_targets = ion_counts$ion_targets,
    positive_ion_targets = ion_counts$positive_ion_targets,
    negative_ion_targets = ion_counts$negative_ion_targets,
    entries = length(entry_ids),
    spectra = as.integer(nrow(entries)),
    positive_entries = if (!nrow(entries)) 0L else length(unique(entries$library_entry_id[entries$ion_mode == "positive"])),
    negative_entries = if (!nrow(entries)) 0L else length(unique(entries$library_entry_id[entries$ion_mode == "negative"])),
    representative = sum(entries$spectrum_type == "representative"),
    consensus = sum(entries$spectrum_type == "consensus"),
    pending_review = sum(coverage$coverage_status %in% c("processed_pending_review", "approved_pending_commit"))
  )
}

library_coverage_label <- function(status) {
  labels <- c(
    in_library = "In library", approved_pending_commit = "Approved, pending commit",
    processing_excluded = "Processing result excluded", processed_pending_review = "Processed, pending review", accepted_ms2_not_processed = "Has MS2, pending processing",
    accepted_eic_without_ms2 = "EIC confirmed, no MS2", eic_candidate_not_accepted = "Not detected",
    no_raw_mapping = "No linked raw sample", no_eic_found = "No EIC found", no_ion_target = "No Ion Target generated"
  )
  unname(labels[[status]] %||% status)
}

write_library_msp <- function(project_root, file) {
  entries <- library_entries(project_root)
  con <- base::file(file, open = "wt", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  if (!nrow(entries)) return(invisible(file))
  for (i in seq_len(nrow(entries))) {
    peaks <- library_spectrum_peaks(project_root, entries$library_spectrum_id[[i]])
    lines <- c(
      paste0("Name: ", entries$preferred_name[[i]]),
      paste0("DB#: ", entries$library_entry_id[[i]]),
      paste0("Formula: ", entries$molecular_formula[[i]] %||% ""),
      paste0("PrecursorMZ: ", format(entries$observed_precursor_mz[[i]], digits = 10)),
      paste0("Precursor_type: ", entries$adduct[[i]]),
      paste0("Ion_mode: ", if (entries$ion_mode[[i]] == "positive") "Positive" else "Negative"),
      paste0("Retention_time: ", library_entry_rt(entries[i, , drop = FALSE]) %||% ""),
      paste0("InChIKey: ", entries$inchikey[[i]] %||% ""),
      paste0("Collision_energy: ", entries$collision_energy[[i]] %||% ""),
      paste0("Spectrum_type: ", entries$spectrum_type[[i]]),
      paste0("Num Peaks: ", nrow(peaks))
    )
    if (nrow(peaks)) lines <- c(lines, paste(format(peaks$mz, digits = 10), format(peaks$intensity, scientific = FALSE, trim = TRUE)))
    writeLines(c(lines, ""), con)
  }
  invisible(file)
}

write_library_mgf <- function(project_root, file) {
  entries <- library_entries(project_root)
  con <- base::file(file, open = "wt", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  if (!nrow(entries)) return(invisible(file))
  for (i in seq_len(nrow(entries))) {
    peaks <- library_spectrum_peaks(project_root, entries$library_spectrum_id[[i]])
    lines <- c(
      "BEGIN IONS",
      paste0("TITLE=", entries$preferred_name[[i]], "|", entries$library_entry_id[[i]]),
      paste0("DB#=", entries$library_entry_id[[i]]),
      paste0("FORMULA=", entries$molecular_formula[[i]] %||% ""),
      paste0("PEPMASS=", format(entries$observed_precursor_mz[[i]], digits = 10)),
      paste0("CHARGE=", abs(entries$charge[[i]]), if (entries$charge[[i]] > 0) "+" else "-"),
      paste0("PRECURSOR_TYPE=", entries$adduct[[i]]),
      paste0("IONMODE=", if (entries$ion_mode[[i]] == "positive") "Positive" else "Negative"),
      paste0("RTINSECONDS=", 60 * library_entry_rt(entries[i, , drop = FALSE])),
      paste0("INCHIKEY=", entries$inchikey[[i]] %||% ""),
      paste0("COLLISION_ENERGY=", entries$collision_energy[[i]] %||% ""),
      paste0("SPECTRUM_TYPE=", entries$spectrum_type[[i]])
    )
    if (nrow(peaks)) lines <- c(lines, paste(format(peaks$mz, digits = 10), format(peaks$intensity, scientific = FALSE, trim = TRUE)))
    writeLines(c(lines, "END IONS", ""), con)
  }
  invisible(file)
}

export_library_bundle <- function(project_root, zip_path) {
  export_dir <- tempfile("library-export-")
  dir.create(export_dir, recursive = TRUE)
  on.exit(unlink(export_dir, recursive = TRUE, force = TRUE), add = TRUE)
  coverage <- library_compound_coverage(project_root)
  coverage$coverage_label <- vapply(coverage$coverage_status, library_coverage_label, character(1L))
  entries <- library_entries(project_root)
  utils::write.csv(coverage, file.path(export_dir, "compound_coverage.csv"), row.names = FALSE, na = "")
  utils::write.csv(entries, file.path(export_dir, "library_entries.csv"), row.names = FALSE, na = "")
  write_library_msp(project_root, file.path(export_dir, "library.msp"))
  write_library_mgf(project_root, file.path(export_dir, "library.mgf"))
  old <- getwd()
  on.exit(setwd(old), add = TRUE)
  setwd(export_dir)
  files <- sort(list.files(".", all.files = FALSE))
  utils::zip(zipfile = zip_path, files = files, flags = "-q")
  invisible(zip_path)
}
