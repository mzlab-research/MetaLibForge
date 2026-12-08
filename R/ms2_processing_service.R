ms2_processing_defaults <- function() {
  list(
    electronic_noise_enabled = TRUE,
    mass_correction_enabled = TRUE,
    dnf_threshold = 2,
    minimum_absolute_intensity = 0,
    minimum_retained_peaks = 3L,
    warning_retained_peaks = 5L,
    protected_top_peaks = 3L,
    max_abs_mass_correction_ppm = 10,
    fragment_tolerance_da = 0.01,
    similarity_threshold = 0.8,
    consensus_min_fraction = 0.5
  )
}

validate_ms2_processing_parameters <- function(parameters = ms2_processing_defaults()) {
  parameters <- utils::modifyList(ms2_processing_defaults(), parameters %||% list())
  numeric_fields <- c(
    "dnf_threshold", "minimum_absolute_intensity", "minimum_retained_peaks",
    "warning_retained_peaks", "protected_top_peaks", "max_abs_mass_correction_ppm", "fragment_tolerance_da",
    "similarity_threshold", "consensus_min_fraction"
  )
  for (field in numeric_fields) {
    value <- suppressWarnings(as.numeric(parameters[[field]]))
    if (!is.finite(value) || value < 0) stop("Invalid MS2 Processing parameters: ", field, call. = FALSE)
    parameters[[field]] <- value
  }
  parameters$minimum_retained_peaks <- as.integer(parameters$minimum_retained_peaks)
  parameters$warning_retained_peaks <- as.integer(parameters$warning_retained_peaks)
  parameters$protected_top_peaks <- as.integer(parameters$protected_top_peaks)
  parameters$electronic_noise_enabled <- isTRUE(parameters$electronic_noise_enabled)
  parameters$mass_correction_enabled <- isTRUE(parameters$mass_correction_enabled)
  if (parameters$dnf_threshold < 1) stop("DNF threshold must be ≥ 1.", call. = FALSE)
  if (parameters$similarity_threshold > 1 || parameters$consensus_min_fraction > 1) {
    stop("Similarity and consensus fraction must be between 0 and 1.", call. = FALSE)
  }
  parameters
}

ms2_processing_units <- function(project_root, ion_mode) {
  ion_mode <- match.arg(ion_mode, c("positive", "negative"))
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT cm.id AS candidate_match_fk, cm.candidate_match_id, c.compound_id, c.preferred_name, c.uploaded_name,",
      "it.ion_target_id, it.adduct, it.theoretical_mz, dp.apex_rt_min AS observed_rt_min,",
      "rf.raw_file_id, rf.sample_name, COUNT(DISTINCT a.source_ms2_fk) AS source_ms2_count,",
      "GROUP_CONCAT(DISTINCT s.collision_energy) AS collision_energies,",
      "mpr.ms2_processing_run_id, mpr.status AS processing_status, mpr.output_type,",
      "mpr.review_status AS processing_review_status, mpr.review_note AS processing_review_note,",
      "mpr.qualified_spectrum_count, mpr.excluded_spectrum_count, mpr.progress_message, mpr.error_message,",
      "ps.processed_spectrum_id AS selected_spectrum_id, ps.retained_peak_count, ps.retained_tic_proportion,",
      "ps.mean_similarity, ps.qc_status, ps.qc_message, le.library_entry_id, le.committed_at AS library_committed_at,",
      "CASE WHEN EXISTS (",
      "SELECT 1 FROM rt_processing_runs rtr JOIN method_configs mc ON mc.status = 'active'",
      "WHERE rtr.import_batch_fk = rf.import_batch_fk AND rtr.is_current = 1 AND rtr.status = 'completed'",
      "AND rtr.ion_mode = CASE WHEN mc.lc_shared_across_ion_modes = 1 THEN 'both' ELSE rf.ion_mode END",
      ") THEN 1 ELSE 0 END AS rt_ready",
      "FROM eic_candidate_reviews cr",
      "JOIN ion_peak_candidate_matches cm ON cm.id = cr.candidate_match_fk",
      "JOIN raw_processing_runs r ON r.id = cm.processing_run_fk AND r.is_current = 1 AND r.status = 'completed'",
      "JOIN detected_chrom_peaks dp ON dp.id = cm.detected_peak_fk",
      "JOIN ion_targets it ON it.id = cm.ion_target_fk AND it.ion_mode = ?",
      "JOIN compounds c ON c.id = it.compound_fk",
      "JOIN raw_files rf ON rf.id = r.raw_file_fk",
      "JOIN peak_ms2_associations a ON a.candidate_match_fk = cm.id",
      "JOIN source_ms2_spectra s ON s.id = a.source_ms2_fk",
      "LEFT JOIN ms2_processing_runs mpr ON mpr.candidate_match_fk = cm.id AND mpr.is_current = 1",
      "LEFT JOIN processed_ms2_spectra ps ON ps.id = mpr.selected_processed_spectrum_fk",
      "LEFT JOIN library_entries le ON le.status = 'active' AND le.deleted_at IS NULL AND (",
      "le.candidate_match_fk = cm.id OR EXISTS (SELECT 1 FROM library_entry_sources s WHERE s.library_entry_fk = le.id AND s.candidate_match_fk = cm.id))",
      "WHERE cr.decision IN ('accepted', 'accepted_ms2_only')",
      "GROUP BY cm.id, mpr.id, ps.id, le.id",
      "ORDER BY c.preferred_name COLLATE NOCASE, it.theoretical_mz, dp.apex_rt_min"
    ),
    params = list(ion_mode)
  )
}

ms2_noise_rules <- function(project_root, ion_mode, enabled_only = FALSE) {
  ion_mode <- match.arg(ion_mode, c("positive", "negative"))
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  sql <- paste(
    "SELECT id, noise_rule_id, rule_name, noise_mz, tolerance_da, source_note, rule_version, enabled",
    "FROM ms2_electronic_noise_rules WHERE project_fk = 1 AND ion_mode = ? AND deleted_at IS NULL"
  )
  if (enabled_only) sql <- paste(sql, "AND enabled = 1")
  DBI::dbGetQuery(conn, paste(sql, "ORDER BY noise_mz"), params = list(ion_mode))
}

save_ms2_noise_rule <- function(project_root, ion_mode, rule_name, noise_mz, tolerance_da = 0.005,
                                source_note = NULL, actor = "user") {
  ion_mode <- match.arg(ion_mode, c("positive", "negative"))
  rule_name <- trim_to_null(rule_name)
  noise_mz <- suppressWarnings(as.numeric(noise_mz))
  tolerance_da <- suppressWarnings(as.numeric(tolerance_da))
  if (is.null(rule_name)) stop("Electronic-noise rule name cannot be empty.", call. = FALSE)
  if (!is.finite(noise_mz) || noise_mz <= 0) stop("Invalid electronic-noise m/z.", call. = FALSE)
  if (!is.finite(tolerance_da) || tolerance_da <= 0) stop("Invalid electronic-noise tolerance.", call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  rule_id <- NULL
  DBI::dbWithTransaction(conn, {
    existing <- DBI::dbGetQuery(
      conn,
      "SELECT id, noise_rule_id FROM ms2_electronic_noise_rules WHERE project_fk = 1 AND ion_mode = ? AND ABS(noise_mz - ?) < 1e-9 AND deleted_at IS NULL",
      params = list(ion_mode, noise_mz)
    )
    if (nrow(existing)) {
      rule_id <- existing$noise_rule_id[[1L]]
      DBI::dbExecute(
        conn,
        "UPDATE ms2_electronic_noise_rules SET rule_name = ?, tolerance_da = ?, source_note = ?, enabled = 1, updated_at = ? WHERE id = ?",
        params = list(rule_name, tolerance_da, db_text(source_note), now, existing$id[[1L]])
      )
    } else {
      rule_id <- next_public_id(conn, "ELECTRONIC_NOISE_RULE")
      DBI::dbExecute(
        conn,
        paste(
          "INSERT INTO ms2_electronic_noise_rules(",
          "noise_rule_id, project_fk, ion_mode, rule_name, noise_mz, tolerance_da, source_note, rule_version, enabled, created_at, updated_at)",
          "VALUES (?, 1, ?, ?, ?, ?, ?, 'v1', 1, ?, ?)"
        ),
        params = list(rule_id, ion_mode, rule_name, noise_mz, tolerance_da, db_text(source_note), now, now)
      )
    }
    db_insert_audit(conn, "ms2_noise_rule_saved", "ms2_electronic_noise_rule", rule_id,
                    list(ion_mode = ion_mode, noise_mz = noise_mz, tolerance_da = tolerance_da), actor)
  })
  rule_id
}

ms2_recommended_electronic_noise_peaks <- function() {
  data.frame(
    name = c(
      "Protonated sulfuric acid, H3SO4⁺",
      "H3SO4⁺·H2O (sulfuric acid monohydrate cluster)",
      "H3SO4⁺·2H2O (sulfuric acid dihydrate cluster)",
      "Phosphate-related background cluster",
      "Phosphate-related background cluster (ΔH from 90.9477)",
      "Chloride-related background cluster",
      "Chloride-related background cluster"
    ),
    noise_mz = c(98.9753, 116.9858, 134.9964, 90.9477, 89.9399, 132.9582, 108.9582),
    stringsAsFactors = FALSE
  )
}

ms2_recommended_noise_choices <- function() {
  catalog <- ms2_recommended_electronic_noise_peaks()
  stats::setNames(as.character(catalog$noise_mz), paste(catalog$name, catalog$noise_mz))
}

ms2_recommended_noise_selected <- function(rules, catalog = ms2_recommended_electronic_noise_peaks()) {
  if (!nrow(rules) || !nrow(catalog)) return(character())
  enabled <- rules[rules$enabled == 1L, , drop = FALSE]
  if (!nrow(enabled)) return(character())
  selected <- catalog$noise_mz[vapply(catalog$noise_mz, function(mz) {
    any(abs(enabled$noise_mz - mz) < 1e-6)
  }, logical(1L))]
  as.character(selected)
}

set_ms2_noise_rule_enabled <- function(project_root, ion_mode, noise_mz, enabled, actor = "user") {
  ion_mode <- match.arg(ion_mode, c("positive", "negative"))
  noise_mz <- suppressWarnings(as.numeric(noise_mz))
  if (!is.finite(noise_mz) || noise_mz <= 0) stop("Invalid electronic-noise m/z.", call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  existing <- DBI::dbGetQuery(
    conn,
    "SELECT id, noise_rule_id FROM ms2_electronic_noise_rules WHERE project_fk = 1 AND ion_mode = ? AND ABS(noise_mz - ?) < 1e-9 AND deleted_at IS NULL",
    params = list(ion_mode, noise_mz)
  )
  if (!nrow(existing)) return(invisible(NULL))
  DBI::dbExecute(
    conn,
    "UPDATE ms2_electronic_noise_rules SET enabled = ?, updated_at = ? WHERE id = ?",
    params = list(as.integer(isTRUE(enabled)), utc_now(), existing$id[[1L]])
  )
  db_insert_audit(
    conn, "ms2_noise_rule_toggled", "ms2_electronic_noise_rule", existing$noise_rule_id[[1L]],
    list(ion_mode = ion_mode, noise_mz = noise_mz, enabled = isTRUE(enabled)), actor
  )
  invisible(existing$noise_rule_id[[1L]])
}

sync_ms2_recommended_noise_rules <- function(project_root, ion_mode, selected_mz = numeric(), actor = "user") {
  ion_mode <- match.arg(ion_mode, c("positive", "negative"))
  catalog <- ms2_recommended_electronic_noise_peaks()
  selected_mz <- suppressWarnings(as.numeric(selected_mz))
  selected_mz <- selected_mz[is.finite(selected_mz) & selected_mz > 0]
  existing <- ms2_noise_rules(project_root, ion_mode)
  for (i in seq_len(nrow(catalog))) {
    mz <- catalog$noise_mz[[i]]
    want_enabled <- any(abs(selected_mz - mz) < 1e-6)
    row <- existing[abs(existing$noise_mz - mz) < 1e-9, , drop = FALSE]
    if (want_enabled) {
      save_ms2_noise_rule(project_root, ion_mode, catalog$name[[i]], mz, 0.005, source_note = "recommended", actor = actor)
    } else if (nrow(row) && row$enabled[[1L]] == 1L) {
      set_ms2_noise_rule_enabled(project_root, ion_mode, mz, FALSE, actor = actor)
    }
  }
  invisible(NULL)
}

dynamic_noise_filter <- function(peaks, parameters = ms2_processing_defaults(), noise_rules = data.frame()) {
  parameters <- validate_ms2_processing_parameters(parameters)
  empty_peaks <- data.frame(
    peak_index = integer(), raw_mz = numeric(), raw_intensity = numeric(),
    processed_mz = numeric(), processed_intensity = numeric(), kept = integer(),
    removal_reason = character(), matched_noise_rule_fk = integer(),
    fragment_formula = character(), formula_error_ppm = numeric(), stringsAsFactors = FALSE
  )
  if (!nrow(peaks)) return(list(peaks = empty_peaks, summary = list(
    raw_peak_count = 0L, electronic_noise_removed_count = 0L, dynamic_noise_removed_count = 0L,
    retained_peak_count = 0L, estimated_noise_level = NA_real_, mass_correction_ppm = NA_real_, retained_tic_proportion = 0,
    qc_status = "excluded", qc_message = "Empty spectrum"
  )))
  result <- data.frame(
    peak_index = seq_len(nrow(peaks)), raw_mz = peaks$mz, raw_intensity = peaks$intensity,
    processed_mz = peaks$mz, processed_intensity = peaks$intensity,
    kept = 1L, removal_reason = NA_character_, matched_noise_rule_fk = NA_integer_,
    fragment_formula = if ("formula" %in% names(peaks)) peaks$formula else NA_character_,
    formula_error_ppm = if ("formula_dppm" %in% names(peaks)) peaks$formula_dppm else NA_real_,
    stringsAsFactors = FALSE
  )
  if (parameters$electronic_noise_enabled && nrow(noise_rules)) {
    for (i in seq_len(nrow(noise_rules))) {
      hit <- result$kept == 1L & abs(result$raw_mz - noise_rules$noise_mz[[i]]) <= noise_rules$tolerance_da[[i]]
      result$kept[hit] <- 0L
      result$removal_reason[hit] <- "electronic_noise"
      result$matched_noise_rule_fk[hit] <- noise_rules$id[[i]]
    }
  }
  available <- which(result$kept == 1L & result$raw_intensity >= parameters$minimum_absolute_intensity)
  below_absolute <- which(result$kept == 1L & result$raw_intensity < parameters$minimum_absolute_intensity)
  result$kept[below_absolute] <- 0L
  result$removal_reason[below_absolute] <- "dynamic_noise"
  estimated_noise <- NA_real_
  if (length(available) > parameters$protected_top_peaks) {
    ordered <- available[order(result$raw_intensity[available])]
    intensities <- result$raw_intensity[ordered]
    signal_start <- length(ordered) + 1L
    if (length(ordered) >= 3L) {
      for (i in 3:length(ordered)) {
        predicted <- stats::median(intensities[seq_len(i - 1L)], na.rm = TRUE)
        if (is.finite(predicted) && predicted > 0 && intensities[[i]] / predicted >= parameters$dnf_threshold) {
          signal_start <- i
          estimated_noise <- predicted
          break
        }
      }
    }
    protect <- tail(ordered, min(parameters$protected_top_peaks, length(ordered)))
    dynamic_remove <- if (signal_start <= length(ordered)) ordered[seq_len(signal_start - 1L)] else
      head(ordered, max(0L, length(ordered) - parameters$protected_top_peaks))
    dynamic_remove <- setdiff(dynamic_remove, protect)
    result$kept[dynamic_remove] <- 0L
    result$removal_reason[dynamic_remove] <- "dynamic_noise"
    if (!is.finite(estimated_noise) && length(dynamic_remove)) {
      estimated_noise <- stats::median(result$raw_intensity[dynamic_remove], na.rm = TRUE)
    }
  }
  retained <- result$kept == 1L
  retained_count <- sum(retained)
  total_tic <- sum(result$raw_intensity, na.rm = TRUE)
  retained_tic <- if (total_tic > 0) sum(result$raw_intensity[retained], na.rm = TRUE) / total_tic else 0
  qc_status <- if (retained_count < parameters$minimum_retained_peaks) "excluded" else if (retained_count < parameters$warning_retained_peaks) "warning" else "pass"
  qc_message <- if (qc_status == "excluded") "Too few fragment peaks after filtering" else if (qc_status == "warning") "Fewer fragment peaks after filtering" else NA_character_
  list(
    peaks = result,
    summary = list(
      raw_peak_count = nrow(result),
      electronic_noise_removed_count = sum(result$removal_reason == "electronic_noise", na.rm = TRUE),
      dynamic_noise_removed_count = sum(result$removal_reason == "dynamic_noise", na.rm = TRUE),
      retained_peak_count = retained_count, estimated_noise_level = estimated_noise,
      mass_correction_ppm = NA_real_, retained_tic_proportion = retained_tic,
      qc_status = qc_status, qc_message = qc_message
    )
  )
}

apply_fragment_mass_correction <- function(filtered, parameters = ms2_processing_defaults()) {
  parameters <- validate_ms2_processing_parameters(parameters)
  if (!parameters$mass_correction_enabled || !nrow(filtered$peaks)) return(filtered)
  calibrants <- filtered$peaks$kept == 1L & is.finite(filtered$peaks$formula_error_ppm) &
    !is.na(filtered$peaks$fragment_formula) & nzchar(filtered$peaks$fragment_formula)
  if (sum(calibrants) < 2L) return(filtered)
  correction <- stats::weighted.mean(
    filtered$peaks$formula_error_ppm[calibrants],
    pmax(filtered$peaks$raw_intensity[calibrants], 1), na.rm = TRUE
  )
  limit <- parameters$max_abs_mass_correction_ppm
  correction <- max(-limit, min(limit, correction))
  filtered$peaks$processed_mz <- filtered$peaks$raw_mz / (1 + correction * 1e-6)
  filtered$summary$mass_correction_ppm <- correction
  filtered
}

normalized_spectrum <- function(peaks) {
  peaks <- peaks[peaks$kept == 1L & peaks$processed_intensity > 0, c("processed_mz", "processed_intensity"), drop = FALSE]
  if (!nrow(peaks)) return(peaks)
  peaks$processed_intensity <- peaks$processed_intensity / max(peaks$processed_intensity)
  peaks
}

ms2_cosine_similarity <- function(a, b, tolerance_da = 0.01) {
  a <- normalized_spectrum(a)
  b <- normalized_spectrum(b)
  if (!nrow(a) || !nrow(b)) return(0)
  used <- rep(FALSE, nrow(b))
  dot <- 0
  for (i in seq_len(nrow(a))) {
    hits <- which(!used & abs(b$processed_mz - a$processed_mz[[i]]) <= tolerance_da)
    if (!length(hits)) next
    j <- hits[[which.min(abs(b$processed_mz[hits] - a$processed_mz[[i]]))]]
    used[[j]] <- TRUE
    dot <- dot + a$processed_intensity[[i]] * b$processed_intensity[[j]]
  }
  denominator <- sqrt(sum(a$processed_intensity^2) * sum(b$processed_intensity^2))
  if (denominator > 0) dot / denominator else 0
}

build_ms2_consensus <- function(cleaned_spectra, tolerance_da = 0.01, min_fraction = 0.5) {
  qualified <- cleaned_spectra[vapply(cleaned_spectra, function(x) x$summary$qc_status != "excluded", logical(1L))]
  if (!length(qualified)) return(data.frame())
  normalized <- lapply(qualified, function(x) normalized_spectrum(x$peaks))
  all_peaks <- do.call(rbind, lapply(seq_along(normalized), function(i) {
    x <- normalized[[i]]
    if (!nrow(x)) return(NULL)
    data.frame(spectrum = i, mz = x$processed_mz, intensity = x$processed_intensity)
  }))
  if (is.null(all_peaks) || !nrow(all_peaks)) return(data.frame())
  all_peaks <- all_peaks[order(all_peaks$mz), , drop = FALSE]
  groups <- integer(nrow(all_peaks))
  group <- 1L
  groups[[1L]] <- group
  center <- all_peaks$mz[[1L]]
  if (nrow(all_peaks) > 1L) {
    for (i in 2:nrow(all_peaks)) {
      if (abs(all_peaks$mz[[i]] - center) > tolerance_da) group <- group + 1L
      groups[[i]] <- group
      center <- mean(all_peaks$mz[groups == group])
    }
  }
  all_peaks$group <- groups
  consensus <- do.call(rbind, lapply(split(all_peaks, all_peaks$group), function(x) {
    support <- length(unique(x$spectrum))
    if (support / length(qualified) < min_fraction) return(NULL)
    data.frame(
      mz = stats::weighted.mean(x$mz, x$intensity), intensity = stats::median(x$intensity) * 100,
      support_count = support, support_fraction = support / length(qualified), stringsAsFactors = FALSE
    )
  }))
  if (is.null(consensus)) data.frame() else consensus[order(consensus$mz), , drop = FALSE]
}

assert_ms2_batch_rt_ready <- function(conn, candidate_match_id) {
  info <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT rf.import_batch_fk, rf.ion_mode, mc.lc_shared_across_ion_modes, ib.batch_id",
      "FROM ion_peak_candidate_matches cm",
      "JOIN raw_processing_runs rpr ON rpr.id = cm.processing_run_fk",
      "JOIN raw_files rf ON rf.id = rpr.raw_file_fk",
      "LEFT JOIN import_batches ib ON ib.id = rf.import_batch_fk",
      "LEFT JOIN method_configs mc ON mc.status = 'active'",
      "WHERE cm.candidate_match_id = ?"
    ),
    params = list(candidate_match_id)
  )
  if (!nrow(info)) stop("Cannot find the candidate peak.", call. = FALSE)
  if (is.na(info$import_batch_fk[[1L]])) {
    stop("Finish RT Processing for this batch before MS2.", call. = FALSE)
  }
  scope <- if (isTRUE(as.logical(info$lc_shared_across_ion_modes[[1L]]))) "both" else info$ion_mode[[1L]]
  run <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT id FROM rt_processing_runs",
      "WHERE import_batch_fk = ? AND ion_mode = ? AND is_current = 1 AND status = 'completed'"
    ),
    params = list(info$import_batch_fk[[1L]], scope)
  )
  if (!nrow(run)) {
    stop("Finish RT Processing for this batch before MS2.", call. = FALSE)
  }
  invisible(TRUE)
}

create_ms2_processing_run <- function(project_root, candidate_match_id, parameters = ms2_processing_defaults(), actor = "user") {
  parameters <- validate_ms2_processing_parameters(parameters)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  run_id <- NULL
  DBI::dbWithTransaction(conn, {
    candidate <- DBI::dbGetQuery(
      conn,
      paste(
        "SELECT cm.id, COUNT(a.id) AS source_count FROM ion_peak_candidate_matches cm",
        "JOIN eic_candidate_reviews cr ON cr.candidate_match_fk = cm.id AND cr.decision IN ('accepted', 'accepted_ms2_only')",
        "JOIN peak_ms2_associations a ON a.candidate_match_fk = cm.id",
        "WHERE cm.candidate_match_id = ? GROUP BY cm.id"
      ),
      params = list(candidate_match_id)
    )
    if (nrow(candidate) != 1L) stop("This candidate peak is not accepted, or it has no Source MS2.", call. = FALSE)
    assert_ms2_batch_rt_ready(conn, candidate_match_id)
    active <- DBI::dbGetQuery(conn, "SELECT status FROM ms2_processing_runs WHERE candidate_match_fk = ? AND is_current = 1", params = list(candidate$id[[1L]]))
    if (nrow(active) && active$status[[1L]] %in% c("queued", "running")) stop("This candidate peak already has a running MS2 task.", call. = FALSE)
    DBI::dbExecute(conn, "UPDATE ms2_processing_runs SET is_current = 0, updated_at = ? WHERE candidate_match_fk = ? AND is_current = 1", params = list(now, candidate$id[[1L]]))
    run_id <- next_public_id(conn, "MS2_PROCESSING_RUN")
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO ms2_processing_runs(",
        "ms2_processing_run_id, candidate_match_fk, status, is_current, parameter_json, source_spectrum_count, progress_message, created_at, updated_at)",
        "VALUES (?, ?, 'queued', 1, ?, ?, 'Waiting', ?, ?)"
      ),
      params = list(run_id, candidate$id[[1L]], as.character(jsonlite::toJSON(parameters, auto_unbox = TRUE)), candidate$source_count[[1L]], now, now)
    )
    db_insert_audit(conn, "ms2_processing_queued", "ms2_processing_run", run_id,
                    list(candidate_match_id = candidate_match_id, parameters = parameters), actor)
  })
  run_id
}

run_ms2_processing <- function(project_root, ms2_processing_run_id, actor = "system",
                               spectra_reader = eic_review_ms2_spectra,
                               annotation_reader = annotate_source_ms2_rmassbank,
                               peak_reader = extract_source_ms2_peaks) {
  conn <- db_connect_project(project_root)
  run <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT mpr.id, mpr.candidate_match_fk, mpr.parameter_json, cm.candidate_match_id, it.ion_mode",
      "FROM ms2_processing_runs mpr JOIN ion_peak_candidate_matches cm ON cm.id = mpr.candidate_match_fk",
      "JOIN ion_targets it ON it.id = cm.ion_target_fk WHERE mpr.ms2_processing_run_id = ?"
    ),
    params = list(ms2_processing_run_id)
  )
  if (nrow(run) != 1L) {
    DBI::dbDisconnect(conn)
    stop("Cannot find the MS2 Processing run.", call. = FALSE)
  }
  parameters <- validate_ms2_processing_parameters(jsonlite::fromJSON(run$parameter_json[[1L]], simplifyVector = TRUE))
  now <- utc_now()
  DBI::dbExecute(conn, "UPDATE ms2_processing_runs SET status = 'running', progress_message = 'Reading and filtering Source MS2', started_at = ?, updated_at = ? WHERE id = ?", params = list(now, now, run$id[[1L]]))
  DBI::dbDisconnect(conn)
  tryCatch({
    spectra <- spectra_reader(project_root, run$candidate_match_id[[1L]])
    rules <- ms2_noise_rules(project_root, run$ion_mode[[1L]], enabled_only = TRUE)
    cleaned <- lapply(seq_len(nrow(spectra)), function(i) {
      spectrum_id <- spectra$source_spectrum_id[[i]]
      annotation <- annotation_reader(project_root, run$candidate_match_id[[1L]], spectrum_id)
      peaks <- annotation$peaks
      if (!nrow(peaks)) peaks <- peak_reader(project_root, spectrum_id)
      filtered <- dynamic_noise_filter(peaks, parameters, rules)
      filtered <- apply_fragment_mass_correction(filtered, parameters)
      filtered$metadata <- spectra[i, , drop = FALSE]
      filtered
    })
    qualified_indices <- which(vapply(cleaned, function(x) x$summary$qc_status != "excluded", logical(1L)))
    similarity <- if (length(qualified_indices) > 1L) {
      pairs <- utils::combn(qualified_indices, 2L)
      vapply(seq_len(ncol(pairs)), function(i) ms2_cosine_similarity(
        cleaned[[pairs[1L, i]]]$peaks, cleaned[[pairs[2L, i]]]$peaks, parameters$fragment_tolerance_da
      ), numeric(1L))
    } else numeric()
    mean_similarity <- if (length(similarity)) mean(similarity) else NA_real_
    collision_energies <- unique(stats::na.omit(spectra$collision_energy[qualified_indices]))
    compatible_collision_energy <- length(collision_energies) <= 1L
    use_consensus <- length(qualified_indices) > 1L && compatible_collision_energy &&
      is.finite(mean_similarity) && mean_similarity >= parameters$similarity_threshold
    consensus <- if (use_consensus) build_ms2_consensus(cleaned, parameters$fragment_tolerance_da, parameters$consensus_min_fraction) else data.frame()
    representative_index <- if (length(qualified_indices)) {
      scores <- vapply(cleaned[qualified_indices], function(x) x$summary$retained_tic_proportion * log1p(x$summary$retained_peak_count), numeric(1L))
      qualified_indices[[which.max(scores)]]
    } else NA_integer_

    persisted <- local({
      conn <- db_connect_project(project_root)
      on.exit(DBI::dbDisconnect(conn), add = TRUE)
      now <- utc_now()
      output_type <- NULL
      DBI::dbWithTransaction(conn, {
      DBI::dbExecute(conn, "DELETE FROM processed_ms2_spectra WHERE processing_run_fk = ?", params = list(run$id[[1L]]))
      output_ids <- integer()
      for (i in seq_along(cleaned)) {
        x <- cleaned[[i]]
        meta <- x$metadata
        spectrum_id <- next_public_id(conn, "PROCESSED_MS2")
        source_fk <- DBI::dbGetQuery(conn, "SELECT id FROM source_ms2_spectra WHERE source_spectrum_id = ?", params = list(meta$source_spectrum_id[[1L]]))$id[[1L]]
        DBI::dbExecute(
          conn,
          paste(
            "INSERT INTO processed_ms2_spectra(",
            "processed_spectrum_id, processing_run_fk, source_ms2_fk, spectrum_type, precursor_mz, collision_energy, retention_time_min,",
            "raw_peak_count, electronic_noise_removed_count, dynamic_noise_removed_count, retained_peak_count, estimated_noise_level, mass_correction_ppm,",
            "retained_tic_proportion, mean_similarity, is_selected, qc_status, qc_message, created_at)",
            "VALUES (?, ?, ?, 'cleaned_source', ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 0, ?, ?, ?)"
          ),
          params = list(
            spectrum_id, run$id[[1L]], source_fk, meta$precursor_mz[[1L]], meta$collision_energy[[1L]], meta$retention_time_min[[1L]],
            x$summary$raw_peak_count, x$summary$electronic_noise_removed_count, x$summary$dynamic_noise_removed_count,
            x$summary$retained_peak_count, x$summary$estimated_noise_level, x$summary$mass_correction_ppm,
            x$summary$retained_tic_proportion, mean_similarity, x$summary$qc_status, db_text(x$summary$qc_message), now
          )
        )
        processed_fk <- DBI::dbGetQuery(conn, "SELECT id FROM processed_ms2_spectra WHERE processed_spectrum_id = ?", params = list(spectrum_id))$id[[1L]]
        peak_rows <- x$peaks
        peak_rows$processed_spectrum_fk <- processed_fk
        peak_rows$created_at <- now
        DBI::dbAppendTable(conn, "processed_ms2_peaks", peak_rows[, c(
          "processed_spectrum_fk", "peak_index", "raw_mz", "raw_intensity", "processed_mz", "processed_intensity",
          "kept", "removal_reason", "matched_noise_rule_fk", "fragment_formula", "formula_error_ppm", "created_at"
        )])
        output_ids[[i]] <- processed_fk
      }
      selected_fk <- NA_integer_
      if (nrow(consensus)) {
        output_type <- "consensus"
        selected_id <- next_public_id(conn, "PROCESSED_MS2")
        precursor_mz <- stats::median(spectra$precursor_mz, na.rm = TRUE)
        rt <- stats::median(spectra$retention_time_min, na.rm = TRUE)
        ce <- if (length(unique(stats::na.omit(spectra$collision_energy))) == 1L) unique(stats::na.omit(spectra$collision_energy))[[1L]] else NA_real_
        DBI::dbExecute(
          conn,
          paste(
            "INSERT INTO processed_ms2_spectra(",
            "processed_spectrum_id, processing_run_fk, spectrum_type, precursor_mz, collision_energy, retention_time_min,",
            "raw_peak_count, retained_peak_count, mass_correction_ppm, retained_tic_proportion, mean_similarity, cluster_label, is_selected, qc_status, created_at)",
            "VALUES (?, ?, 'consensus', ?, ?, ?, ?, ?, ?, 1, ?, 'cluster_A', 1, 'pass', ?)"
          ),
          params = list(
            selected_id, run$id[[1L]], precursor_mz, ce, rt, nrow(consensus), nrow(consensus),
            {
              corrections <- vapply(cleaned[qualified_indices], function(x) x$summary$mass_correction_ppm, numeric(1L))
              if (any(is.finite(corrections))) stats::median(corrections[is.finite(corrections)]) else NA_real_
            },
            mean_similarity, now
          )
        )
        selected_fk <- DBI::dbGetQuery(conn, "SELECT id FROM processed_ms2_spectra WHERE processed_spectrum_id = ?", params = list(selected_id))$id[[1L]]
        consensus_peaks <- data.frame(
          processed_spectrum_fk = selected_fk, peak_index = seq_len(nrow(consensus)), raw_mz = consensus$mz,
          raw_intensity = consensus$intensity, processed_mz = consensus$mz, processed_intensity = consensus$intensity,
          kept = 1L, removal_reason = NA_character_, matched_noise_rule_fk = NA_integer_, fragment_formula = NA_character_,
          formula_error_ppm = NA_real_, created_at = now
        )
        DBI::dbAppendTable(conn, "processed_ms2_peaks", consensus_peaks)
      } else if (!is.na(representative_index)) {
        output_type <- "representative"
        selected_fk <- output_ids[[representative_index]]
        DBI::dbExecute(conn, "UPDATE processed_ms2_spectra SET spectrum_type = 'representative', is_selected = 1 WHERE id = ?", params = list(selected_fk))
      }
      qualified_count <- length(qualified_indices)
      excluded_count <- length(cleaned) - qualified_count
      final_status <- if (is.na(selected_fk)) "failed" else "completed"
      message <- if (is.na(selected_fk)) "No Source MS2 passed basic QC" else if (output_type == "consensus") {
        "A consensus spectrum was generated"
      } else if (!compatible_collision_energy && length(qualified_indices) > 1L) {
        "Collision energies are incompatible; a representative spectrum was selected"
      } else "A representative spectrum was selected"
      DBI::dbExecute(
        conn,
        paste(
          "UPDATE ms2_processing_runs SET status = ?, qualified_spectrum_count = ?, excluded_spectrum_count = ?,",
          "output_type = ?, selected_processed_spectrum_fk = ?, progress_message = ?, error_message = ?, completed_at = ?, updated_at = ? WHERE id = ?"
        ),
        params = list(final_status, qualified_count, excluded_count, db_text(output_type), selected_fk, message,
                      if (final_status == "failed") message else NA_character_, now, now, run$id[[1L]])
      )
      db_insert_audit(conn, "ms2_processing_completed", "ms2_processing_run", ms2_processing_run_id,
                      list(output_type = output_type, qualified = qualified_count, excluded = excluded_count, mean_similarity = mean_similarity), actor)
      })
      list(output_type = output_type)
    })
    list(run_id = ms2_processing_run_id, output_type = persisted$output_type, qualified = length(qualified_indices), excluded = length(cleaned) - length(qualified_indices), mean_similarity = mean_similarity)
  }, error = function(e) {
    conn <- db_connect_project(project_root)
    on.exit(DBI::dbDisconnect(conn), add = TRUE)
    now <- utc_now()
    DBI::dbExecute(conn, "UPDATE ms2_processing_runs SET status = 'failed', error_message = ?, progress_message = 'Processing failed', completed_at = ?, updated_at = ? WHERE ms2_processing_run_id = ?",
                   params = list(conditionMessage(e), now, now, ms2_processing_run_id))
    stop(e)
  })
}

run_pending_ms2_processing <- function(project_root, ion_mode, parameters = ms2_processing_defaults(),
                                       actor = "user", runner = run_ms2_processing) {
  units <- ms2_processing_units(project_root, ion_mode)
  if (!nrow(units)) return(list(processed = 0L, skipped = 0L, failed = 0L, errors = character()))
  pending <- is.na(units$processing_status) | units$processing_status %in% c("failed")
  ready <- !is.na(as.integer(units$rt_ready)) & as.integer(units$rt_ready) == 1L
  processable <- pending & ready
  skipped <- as.integer(sum(!processable))
  processed <- 0L
  failed <- 0L
  errors <- character()
  for (i in which(processable)) {
    tryCatch({
      run_id <- create_ms2_processing_run(project_root, units$candidate_match_id[[i]], parameters, actor = actor)
      runner(project_root, run_id, actor = actor)
      processed <- processed + 1L
    }, error = function(e) {
      failed <<- failed + 1L
      errors <<- c(errors, paste0(units$candidate_match_id[[i]], ": ", conditionMessage(e)))
    })
  }
  list(processed = processed, skipped = skipped, failed = failed, errors = errors)
}

ms2_processing_result <- function(project_root, ms2_processing_run_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  spectra <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT ps.*, s.source_spectrum_id FROM processed_ms2_spectra ps",
      "LEFT JOIN source_ms2_spectra s ON s.id = ps.source_ms2_fk",
      "JOIN ms2_processing_runs r ON r.id = ps.processing_run_fk",
      "WHERE r.ms2_processing_run_id = ? ORDER BY ps.is_selected DESC, ps.id"
    ),
    params = list(ms2_processing_run_id)
  )
  peaks <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT p.*, ps.processed_spectrum_id FROM processed_ms2_peaks p",
      "JOIN processed_ms2_spectra ps ON ps.id = p.processed_spectrum_fk",
      "JOIN ms2_processing_runs r ON r.id = ps.processing_run_fk",
      "WHERE r.ms2_processing_run_id = ? ORDER BY ps.id, p.peak_index"
    ),
    params = list(ms2_processing_run_id)
  )
  list(spectra = spectra, peaks = peaks)
}
