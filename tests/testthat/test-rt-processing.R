testthat::test_that("migration 015 creates RT processing storage", {
  snapshot <- create_project(new_test_parent(), "RT schema", ion_modes = "positive")
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  testthat::expect_true(all(c(
    "rt_internal_standards", "rt_processing_runs", "rt_calibration_points",
    "unified_retention_times", "library_entry_sources"
  ) %in% DBI::dbListTables(conn)))
  testthat::expect_true("unified_rt_min" %in% DBI::dbGetQuery(conn, "PRAGMA table_info(library_entries)")$name)
  idx <- DBI::dbGetQuery(conn, "PRAGMA index_list(library_spectra)")
  testthat::expect_true(any(idx$name == "idx_library_spectrum_entry_energy"))
})

testthat::test_that("RT calibration uses the requested model and does not infer one", {
  testthat::expect_error(fit_rt_calibration(c(2, 8), c(2.1, 8.4)), "Select a calibration model")

  shift_one <- fit_rt_calibration(5, 5.2, "shift")
  testthat::expect_identical(shift_one$type, "shift")
  testthat::expect_equal(apply_rt_calibration(6, shift_one), 6.2)

  shift_two <- fit_rt_calibration(c(2.2, 8.4), c(2.0, 8.0), "shift")
  testthat::expect_equal(shift_two$shift, mean(c(2.0 - 2.2, 8.0 - 8.4)))
  testthat::expect_equal(apply_rt_calibration(5, shift_two), 5 + shift_two$shift)

  linear_two <- fit_rt_calibration(c(2, 8), c(2.1, 8.4), "linear")
  testthat::expect_identical(linear_two$type, "linear")
  testthat::expect_equal(apply_rt_calibration(5, linear_two), 5.25)

  observed <- c(2, 5, 9)
  reference <- c(2.2, 5.4, 8.8)
  linear_many <- fit_rt_calibration(observed, reference, "linear")
  fit <- stats::lm(reference ~ observed)
  testthat::expect_equal(linear_many$slope, unname(stats::coef(fit)[["observed"]]))
  testthat::expect_equal(linear_many$intercept, unname(stats::coef(fit)[["(Intercept)"]]))
  testthat::expect_equal(
    apply_rt_calibration(4, linear_many),
    unname(stats::coef(fit)[["observed"]]) * 4 + unname(stats::coef(fit)[["(Intercept)"]])
  )

  piece <- fit_rt_calibration(c(1, 5, 10), c(1.1, 5.2, 9.8), "piecewise_linear")
  testthat::expect_identical(piece$type, "piecewise_linear")
  testthat::expect_equal(apply_rt_calibration(5, piece), 5.2)
  testthat::expect_equal(apply_rt_calibration(c(0, 7.5, 12), piece), c(
    1.1 + (5.2 - 1.1) / (5 - 1) * (0 - 1),
    5.2 + (9.8 - 5.2) / (10 - 5) * (7.5 - 5),
    9.8 + (9.8 - 5.2) / (10 - 5) * (12 - 10)
  ))

  testthat::expect_error(fit_rt_calibration(c(2, 8), c(2.1, 8.4), "piecewise_linear"), "Piecewise linear needs at least 3 internal standards")
  testthat::expect_error(fit_rt_calibration(5, 5.2, "linear"), "Linear calibration needs at least 2 internal standards")
  testthat::expect_error(fit_rt_calibration(c(3, 3), c(1, 2), "linear"), "observed RT")
})

add_accepted_rt_peak <- function(root, raw_file_id, compound_id, observed_rt) {
  conn <- db_connect_project(root)
  disconnect <- TRUE
  on.exit(if (disconnect && DBI::dbIsValid(conn)) DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  raw_file <- DBI::dbGetQuery(
    conn, "SELECT id, ion_mode FROM raw_files WHERE raw_file_id = ?",
    params = list(raw_file_id)
  )
  raw_fk <- raw_file$id[[1L]]
  compound_fk <- DBI::dbGetQuery(
    conn, "SELECT id FROM compounds WHERE compound_id = ?",
    params = list(compound_id)
  )$id[[1L]]
  run_fk <- DBI::dbGetQuery(
    conn,
    "SELECT id FROM raw_processing_runs WHERE raw_file_fk = ? AND is_current = 1 LIMIT 1",
    params = list(raw_fk)
  )$id[[1L]]
  mapping_fk <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT id FROM raw_file_compound_mappings",
      "WHERE raw_file_fk = ? AND compound_fk = ? AND deleted_at IS NULL"
    ),
    params = list(raw_fk, compound_fk)
  )$id[[1L]]
  target <- DBI::dbGetQuery(
    conn,
    "SELECT id, theoretical_mz FROM ion_targets WHERE compound_fk = ? AND ion_mode = ? AND deleted_at IS NULL LIMIT 1",
    params = list(compound_fk, raw_file$ion_mode[[1L]])
  )
  next_index <- DBI::dbGetQuery(
    conn,
    "SELECT COALESCE(MAX(xcms_peak_index), 0) + 1 AS n FROM detected_chrom_peaks WHERE processing_run_fk = ?",
    params = list(run_fk)
  )$n[[1L]]
  next_rank <- DBI::dbGetQuery(
    conn,
    "SELECT COALESCE(MAX(candidate_rank), 0) + 1 AS n FROM ion_peak_candidate_matches WHERE processing_run_fk = ? AND ion_target_fk = ?",
    params = list(run_fk, target$id[[1L]])
  )$n[[1L]]
  peak_id <- next_public_id(conn, "DETECTED_PEAK")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO detected_chrom_peaks(detected_peak_id, processing_run_fk, raw_file_fk, xcms_peak_index, mz, mz_min, mz_max,",
      "apex_rt_min, rt_min, rt_max, peak_area, baseline_corrected_area, apex_intensity, signal_to_noise, peak_width_sec, gaussian_fit, quality_score, quality_status, created_at)",
      "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 100000, 90000, 30000, 20, 6, 0.95, 0.95, 'qualified', ?)"
    ),
    params = list(
      peak_id, run_fk, raw_fk, next_index, target$theoretical_mz[[1L]], target$theoretical_mz[[1L]] - 0.001,
      target$theoretical_mz[[1L]] + 0.001, observed_rt, observed_rt - 0.05, observed_rt + 0.05, now
    )
  )
  peak_fk <- DBI::dbGetQuery(
    conn, "SELECT id FROM detected_chrom_peaks WHERE detected_peak_id = ?",
    params = list(peak_id)
  )$id[[1L]]
  candidate_id <- next_public_id(conn, "PEAK_CANDIDATE")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO ion_peak_candidate_matches(candidate_match_id, processing_run_fk, mapping_fk, detected_peak_fk, ion_target_fk, reference_rt_min,",
      "mass_error_ppm, rt_error_min, match_strategy, candidate_rank, match_score, created_at)",
      "VALUES (?, ?, ?, ?, ?, NULL, 0, NULL, 'mz_only', ?, 1, ?)"
    ),
    params = list(candidate_id, run_fk, mapping_fk, peak_fk, target$id[[1L]], next_rank, now)
  )
  DBI::dbDisconnect(conn)
  disconnect <- FALSE
  save_eic_candidate_reviews(root, candidate_id, "accepted", actor = "test")
  candidate_id
}

rt_processing_test_fixture <- function() {
  snapshot <- create_project(new_test_parent(), "RT processing", ion_modes = "positive")
  gradient <- data.frame(
    time_min = c(0, 10), mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95), flow_rate_ml_min = c(0.3, 0.3)
  )
  save_method_configuration(
    snapshot$root,
    list(column_name = "Test", mobile_phase_a = "Water", mobile_phase_b = "ACN", runtime_min = 10),
    "positive", gradient,
    list(positive = list(instrument_model = "Test MS", acquisition_type = "DDA", ms1_min_mz = 50, ms1_max_mz = 1000))
  )
  compounds <- list(
    is_a = list(name = "IS-A", formula = "C8H10N4O2", mass = 194.080376, reference_rt = 2.0, observed_rt = 2.2),
    is_b = list(name = "IS-B", formula = "C9H8O4", mass = 180.042259, reference_rt = 8.0, observed_rt = 8.4),
    analyte = list(name = "Analyte-C", formula = "C6H6O", mass = 94.041865, reference_rt = 5.0, observed_rt = 5.3)
  )
  compound_ids <- list()
  for (key in names(compounds)) {
    spec <- compounds[[key]]
    compound_id <- commit_standard_record(snapshot$root, spec$name)$compound_id
    conn <- db_connect_project(snapshot$root)
    DBI::dbExecute(
      conn, "UPDATE compounds SET molecular_formula = ?, monoisotopic_mass = ?, updated_at = ? WHERE compound_id = ?",
      params = list(spec$formula, spec$mass, utc_now(), compound_id)
    )
    DBI::dbDisconnect(conn)
    save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+")
    compound_ids[[key]] <- compound_id
  }
  raw_source <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", raw_source)
  batch_id <- create_raw_file_import_batch(snapshot$root, "RT-QC batch")
  imported <- import_raw_file(
    snapshot$root, raw_source, "positive",
    import_batch_id = batch_id, sample_name = "RT-QC"
  )
  save_raw_file_mapping(snapshot$root, imported$raw_file_id, unlist(compound_ids, use.names = FALSE))
  processing_run_id <- create_raw_processing_run(snapshot$root, imported$raw_file_id)
  candidate_ids <- list()
  for (key in names(compounds)) {
    spec <- compounds[[key]]
    candidate_ids[[key]] <- add_accepted_rt_peak(
      snapshot$root, imported$raw_file_id, compound_ids[[key]], spec$observed_rt
    )
  }
  conn <- db_connect_project(snapshot$root)
  now <- utc_now()
  peak_index <- length(compounds)
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE raw_processing_runs SET status = 'completed', detected_peak_count = ?, qualified_peak_count = ?,",
      "candidate_match_count = ?, completed_at = ?, updated_at = ? WHERE processing_run_id = ?"
    ),
    params = list(peak_index, peak_index, peak_index, now, now, processing_run_id)
  )
  DBI::dbDisconnect(conn)
  list(
    snapshot = snapshot,
    compound_ids = compound_ids,
    candidate_ids = candidate_ids,
    compounds = compounds,
    import_batch_id = batch_id,
    raw_file_id = imported$raw_file_id
  )
}

mark_current_raw_processing_completed <- function(root, raw_file_id, peak_count = 1L) {
  conn <- db_connect_project(root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE raw_processing_runs SET status = 'completed', detected_peak_count = ?, qualified_peak_count = ?,",
      "candidate_match_count = ?, completed_at = ?, updated_at = ?",
      "WHERE is_current = 1 AND raw_file_fk = (SELECT id FROM raw_files WHERE raw_file_id = ?)"
    ),
    params = list(peak_count, peak_count, peak_count, now, now, raw_file_id)
  )
}

shared_lc_rt_processing_fixture <- function() {
  snapshot <- create_project(new_test_parent(), "RT shared LC", ion_modes = c("positive", "negative"))
  gradient <- data.frame(
    time_min = c(0, 10), mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95), flow_rate_ml_min = c(0.3, 0.3)
  )
  save_method_configuration(
    snapshot$root,
    list(column_name = "Test", mobile_phase_a = "Water", mobile_phase_b = "ACN",
         runtime_min = 10, lc_shared_across_ion_modes = 1),
    c("positive", "negative"),
    gradient,
    list(
      positive = list(instrument_model = "Test MS", acquisition_type = "DDA", ms1_min_mz = 50, ms1_max_mz = 1000),
      negative = list(instrument_model = "Test MS", acquisition_type = "DDA", ms1_min_mz = 50, ms1_max_mz = 1000)
    )
  )
  compounds <- list(
    is_a = list(name = "IS-A", formula = "C8H10N4O2", mass = 194.080376, reference_rt = 2.0, pos_rt = 2.2, neg_rt = 2.2),
    analyte = list(name = "Analyte-C", formula = "C6H6O", mass = 94.041865, reference_rt = 5.0, pos_rt = 5.0, neg_rt = 5.4)
  )
  compound_ids <- list()
  for (key in names(compounds)) {
    spec <- compounds[[key]]
    compound_id <- commit_standard_record(snapshot$root, spec$name)$compound_id
    conn <- db_connect_project(snapshot$root)
    DBI::dbExecute(
      conn, "UPDATE compounds SET molecular_formula = ?, monoisotopic_mass = ?, updated_at = ? WHERE compound_id = ?",
      params = list(spec$formula, spec$mass, utc_now(), compound_id)
    )
    DBI::dbDisconnect(conn)
    save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+")
    save_ion_targets(snapshot$root, "negative", compound_id, "[M-H]-")
    compound_ids[[key]] <- compound_id
  }
  raw_pos <- tempfile(fileext = ".mzML")
  raw_neg <- tempfile(fileext = ".mzML")
  writeLines("<mzML positive />", raw_pos)
  writeLines("<mzML negative />", raw_neg)
  batch_id <- create_raw_file_import_batch(snapshot$root, "RT-shared batch")
  imported_pos <- import_raw_file(
    snapshot$root, raw_pos, "positive",
    import_batch_id = batch_id, sample_name = "RT-QC-pos"
  )
  imported_neg <- import_raw_file(
    snapshot$root, raw_neg, "negative",
    import_batch_id = batch_id, sample_name = "RT-QC-neg"
  )
  mapped_ids <- unlist(compound_ids, use.names = FALSE)
  save_raw_file_mapping(snapshot$root, imported_pos$raw_file_id, mapped_ids)
  save_raw_file_mapping(snapshot$root, imported_neg$raw_file_id, mapped_ids)
  create_raw_processing_run(snapshot$root, imported_pos$raw_file_id)
  create_raw_processing_run(snapshot$root, imported_neg$raw_file_id)
  for (key in names(compounds)) {
    spec <- compounds[[key]]
    add_accepted_rt_peak(snapshot$root, imported_pos$raw_file_id, compound_ids[[key]], spec$pos_rt)
    add_accepted_rt_peak(snapshot$root, imported_neg$raw_file_id, compound_ids[[key]], spec$neg_rt)
  }
  mark_current_raw_processing_completed(snapshot$root, imported_pos$raw_file_id, length(compounds))
  mark_current_raw_processing_completed(snapshot$root, imported_neg$raw_file_id, length(compounds))
  list(
    snapshot = snapshot,
    compound_ids = compound_ids,
    compounds = compounds,
    import_batch_id = batch_id,
    raw_file_id_positive = imported_pos$raw_file_id,
    raw_file_id_negative = imported_neg$raw_file_id
  )
}

testthat::test_that("RT processing calibrates accepted peaks without rewriting Ion Target RT", {
  fixture <- rt_processing_test_fixture()
  root <- fixture$snapshot$root
  batch_id <- fixture$import_batch_id
  testthat::expect_error(run_rt_processing(root, batch_id, "positive", calibration_model = "linear", actor = "test"), "internal standard")
  save_rt_internal_standards(root, "positive", c(fixture$compound_ids$is_a, fixture$compound_ids$is_b), actor = "test")
  save_rt_reference_rts(
    root, "positive",
    stats::setNames(
      c(2.0, 8.0, 5.0),
      c(fixture$compound_ids$is_a, fixture$compound_ids$is_b, fixture$compound_ids$analyte)
    ),
    actor = "test"
  )
  observations <- rt_accepted_observations(root, "positive", batch_id)
  testthat::expect_equal(nrow(observations), 3L)
  testthat::expect_true(all(c("compound_id", "observed_rt_min", "reference_rt_min", "is_internal_standard") %in% names(observations)))
  testthat::expect_equal(sum(observations$is_internal_standard == 1L), 2L)
  first <- run_rt_processing(root, batch_id, "positive", calibration_model = "linear", actor = "test")
  testthat::expect_identical(first$calibration_type, "linear")
  result <- rt_processing_result(root, "positive", batch_id)
  expected <- apply_rt_calibration(5.3, fit_rt_calibration(c(2.2, 8.4), c(2.0, 8.0), "linear"))
  analyte <- result$unified[result$unified$compound_id == fixture$compound_ids$analyte, ]
  testthat::expect_equal(analyte$unified_rt_min[[1L]], expected, tolerance = 1e-10)
  is_a <- result$unified[result$unified$compound_id == fixture$compound_ids$is_a, ]
  testthat::expect_equal(is_a$unified_rt_min[[1L]], 2.0, tolerance = 1e-10)
  conn <- db_connect_project(root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  stored <- DBI::dbGetQuery(
    conn,
    "SELECT c.compound_id, rr.reference_rt_min FROM reference_retention_times rr JOIN compounds c ON c.id = rr.compound_fk WHERE c.compound_id = ?",
    params = list(fixture$compound_ids$analyte)
  )
  testthat::expect_equal(stored$reference_rt_min[[1L]], 5.0)
  second <- run_rt_processing(root, batch_id, "positive", calibration_model = "linear", actor = "test")
  testthat::expect_false(identical(second$rt_processing_run_id, first$rt_processing_run_id))
  runs <- DBI::dbGetQuery(conn, "SELECT rt_processing_run_id, is_current FROM rt_processing_runs ORDER BY id")
  testthat::expect_equal(sum(runs$is_current == 1L), 1L)
  testthat::expect_identical(runs$rt_processing_run_id[runs$is_current == 1L], second$rt_processing_run_id)
})

testthat::test_that("RT observations ignore Accept MS2-only candidates", {
  fixture <- rt_processing_test_fixture()
  root <- fixture$snapshot$root
  batch_id <- fixture$import_batch_id
  extra_id <- add_accepted_rt_peak(root, fixture$raw_file_id, fixture$compound_ids$analyte, 9.9)
  save_eic_candidate_reviews(root, extra_id, "accepted_ms2_only", actor = "test")
  observations <- rt_accepted_observations(root, "positive", batch_id)
  analyte <- observations[observations$compound_id == fixture$compound_ids$analyte, ]
  testthat::expect_equal(nrow(analyte), 1L)
  testthat::expect_equal(analyte$observed_rt_min[[1L]], 5.3)
})

testthat::test_that("RT processing is per import batch and means replicate peaks first", {
  fixture <- rt_processing_test_fixture()
  root <- fixture$snapshot$root
  batch_id <- fixture$import_batch_id
  add_accepted_rt_peak(root, fixture$raw_file_id, fixture$compound_ids$analyte, 5.5)
  summaries <- rt_compound_summaries(root, "positive", batch_id)
  analyte <- summaries[summaries$compound_id == fixture$compound_ids$analyte, ]
  testthat::expect_equal(analyte$observation_count[[1L]], 2L)
  testthat::expect_equal(analyte$observed_rt_mean_min[[1L]], mean(c(5.3, 5.5)))
  testthat::expect_equal(analyte$observed_rt_min_min[[1L]], 5.3)
  testthat::expect_equal(analyte$observed_rt_max_min[[1L]], 5.5)
  save_rt_internal_standards(root, "positive", c(fixture$compound_ids$is_a, fixture$compound_ids$is_b), actor = "test")
  save_rt_reference_rts(root, "positive", stats::setNames(c(2.0, 8.0), c(fixture$compound_ids$is_a, fixture$compound_ids$is_b)), actor = "test")
  result <- run_rt_processing(root, batch_id, "positive", calibration_model = "linear", actor = "test")
  testthat::expect_identical(result$calibration_type, "linear")
  stored <- rt_processing_result(root, "positive", batch_id)
  expected <- apply_rt_calibration(mean(c(5.3, 5.5)), fit_rt_calibration(c(2.2, 8.4), c(2.0, 8.0), "linear"))
  analyte_u <- stored$unified[stored$unified$compound_id == fixture$compound_ids$analyte, ]
  testthat::expect_equal(analyte_u$unified_rt_min[[1L]], expected, tolerance = 1e-10)
})

testthat::test_that("RT processing requires ion mode unless LC is shared", {
  fixture <- rt_processing_test_fixture()
  root <- fixture$snapshot$root
  batch_id <- fixture$import_batch_id
  save_rt_internal_standards(
    root, "positive", c(fixture$compound_ids$is_a, fixture$compound_ids$is_b), actor = "test"
  )
  save_rt_reference_rts(
    root, "positive",
    stats::setNames(c(2.0, 8.0), c(fixture$compound_ids$is_a, fixture$compound_ids$is_b)),
    actor = "test"
  )
  testthat::expect_error(run_rt_processing(root, batch_id, calibration_model = "linear"), "Specify the ion mode")
  result <- run_rt_processing(root, batch_id, "positive", calibration_model = "linear", actor = "test")
  testthat::expect_identical(result$calibration_type, "linear")
})

testthat::test_that("RT observations are isolated by import batch", {
  fixture <- rt_processing_test_fixture()
  root <- fixture$snapshot$root
  batch_a <- fixture$import_batch_id
  raw_source_b <- tempfile(fileext = ".mzML")
  writeLines("<mzML batch-b />", raw_source_b)
  batch_b <- create_raw_file_import_batch(root, "RT-QC batch B")
  imported_b <- import_raw_file(
    root, raw_source_b, "positive",
    import_batch_id = batch_b, sample_name = "RT-QC-B"
  )
  save_raw_file_mapping(root, imported_b$raw_file_id, fixture$compound_ids$analyte)
  create_raw_processing_run(root, imported_b$raw_file_id)
  add_accepted_rt_peak(root, imported_b$raw_file_id, fixture$compound_ids$analyte, 9.9)
  mark_current_raw_processing_completed(root, imported_b$raw_file_id, 1L)

  batch_a_summaries <- rt_compound_summaries(root, "positive", batch_a)
  analyte_a <- batch_a_summaries[batch_a_summaries$compound_id == fixture$compound_ids$analyte, ]
  testthat::expect_equal(analyte_a$observed_rt_mean_min[[1L]], 5.3)

  batch_b_summaries <- rt_compound_summaries(root, "positive", batch_b)
  testthat::expect_equal(nrow(batch_b_summaries), 1L)
  testthat::expect_identical(batch_b_summaries$compound_id[[1L]], fixture$compound_ids$analyte)
  testthat::expect_equal(batch_b_summaries$observed_rt_mean_min[[1L]], 9.9)
  testthat::expect_false(
    any(batch_b_summaries$compound_id %in% c(fixture$compound_ids$is_a, fixture$compound_ids$is_b))
  )
})

testthat::test_that("shared LC RT processing uses both ion modes in one run", {
  fixture <- shared_lc_rt_processing_fixture()
  root <- fixture$snapshot$root
  batch_id <- fixture$import_batch_id
  save_rt_internal_standards(root, "positive", fixture$compound_ids$is_a, actor = "test")
  save_rt_reference_rts(
    root, "positive",
    stats::setNames(
      c(2.0, 5.0),
      c(fixture$compound_ids$is_a, fixture$compound_ids$analyte)
    ),
    actor = "test"
  )

  conn <- db_connect_project(root, read_only = TRUE)
  on.exit(if (DBI::dbIsValid(conn)) DBI::dbDisconnect(conn), add = TRUE)
  istd <- DBI::dbGetQuery(
    conn,
    "SELECT ion_mode FROM rt_internal_standards WHERE enabled = 1 AND deleted_at IS NULL"
  )
  testthat::expect_identical(unique(istd$ion_mode), "both")
  refs <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT c.compound_id, rr.ion_mode, rr.reference_rt_min FROM reference_retention_times rr",
      "JOIN compounds c ON c.id = rr.compound_fk",
      "WHERE rr.deleted_at IS NULL ORDER BY c.compound_id, rr.ion_mode"
    )
  )
  testthat::expect_false(any(refs$ion_mode == "both"))
  testthat::expect_equal(nrow(refs), 4L)
  analyte_refs <- refs[refs$compound_id == fixture$compound_ids$analyte, ]
  testthat::expect_setequal(analyte_refs$ion_mode, c("positive", "negative"))
  testthat::expect_true(all(analyte_refs$reference_rt_min == 5.0))

  summaries <- rt_compound_summaries(root, NULL, batch_id)
  analyte <- summaries[summaries$compound_id == fixture$compound_ids$analyte, ]
  testthat::expect_equal(analyte$observed_rt_mean_min[[1L]], 5.2)

  result <- run_rt_processing(root, batch_id, calibration_model = "shift", actor = "test")
  testthat::expect_identical(result$calibration_type, "shift")
  run <- DBI::dbGetQuery(
    conn,
    "SELECT ion_mode, import_batch_fk, is_current FROM rt_processing_runs WHERE is_current = 1"
  )
  testthat::expect_equal(nrow(run), 1L)
  testthat::expect_identical(run$ion_mode[[1L]], "both")
  testthat::expect_equal(as.integer(run$is_current[[1L]]), 1L)
  batch_fk <- DBI::dbGetQuery(
    conn, "SELECT id FROM import_batches WHERE batch_id = ?",
    params = list(batch_id)
  )$id[[1L]]
  testthat::expect_equal(run$import_batch_fk[[1L]], batch_fk)

  stored <- rt_processing_result(root, NULL, batch_id)
  analyte_u <- stored$unified[stored$unified$compound_id == fixture$compound_ids$analyte, ]
  testthat::expect_equal(analyte_u$observed_rt_mean_min[[1L]], 5.2)
})

testthat::test_that("shared LC treats disagreeing pos/neg reference RTs as a data error", {
  fixture <- shared_lc_rt_processing_fixture()
  root <- fixture$snapshot$root
  batch_id <- fixture$import_batch_id
  save_rt_internal_standards(root, "positive", fixture$compound_ids$is_a, actor = "test")
  save_rt_reference_rts(
    root, "positive",
    stats::setNames(c(2.0, 5.0), c(fixture$compound_ids$is_a, fixture$compound_ids$analyte)),
    actor = "test"
  )
  conn <- db_connect_project(root)
  on.exit(if (DBI::dbIsValid(conn)) DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE reference_retention_times SET reference_rt_min = 2.5",
      "WHERE ion_mode = 'negative' AND compound_fk = (SELECT id FROM compounds WHERE compound_id = ?)"
    ),
    params = list(fixture$compound_ids$is_a)
  )
  DBI::dbDisconnect(conn)

  testthat::expect_error(rt_compound_summaries(root, NULL, batch_id), "do not match")
  testthat::expect_error(run_rt_processing(root, batch_id, calibration_model = "linear"), "do not match")
})

testthat::test_that("RT processing skips project IS missing from the batch and fails when none remain", {
  fixture <- rt_processing_test_fixture()
  root <- fixture$snapshot$root
  extra <- commit_standard_record(root, "Absent-IS")$compound_id
  save_rt_internal_standards(root, "positive", extra, actor = "test")
  save_rt_reference_rts(root, "positive", stats::setNames(1.0, extra), actor = "test")
  testthat::expect_error(run_rt_processing(root, fixture$import_batch_id, "positive", calibration_model = "linear", actor = "test"), "internal standard")
  save_rt_internal_standards(
    root, "positive", c(extra, fixture$compound_ids$is_a, fixture$compound_ids$is_b), actor = "test"
  )
  save_rt_reference_rts(
    root, "positive",
    stats::setNames(c(1.0, 2.0, 8.0), c(extra, fixture$compound_ids$is_a, fixture$compound_ids$is_b)),
    actor = "test"
  )
  result <- run_rt_processing(root, fixture$import_batch_id, "positive", calibration_model = "linear", actor = "test")
  testthat::expect_equal(result$is_count, 2L)
})

testthat::test_that("RT Processing UI is batch scoped and reference RT is editable", {
  snapshot <- create_project(new_test_parent(), "RT UI batches", ion_modes = c("positive", "negative"))
  html <- htmltools::renderTags(rt_processing_workspace_ui(function(id) paste0("rt-", id), snapshot))$html
  testthat::expect_match(html, "rt-import_batch_id", fixed = TRUE)
  testthat::expect_match(html, "rt-is_table", fixed = TRUE)
  testthat::expect_match(html, "rt-run_processing", fixed = TRUE)
  testthat::expect_match(html, "rt-rename_batch", fixed = TRUE)
  testthat::expect_match(html, "rt-calibration_plot", fixed = TRUE)
  testthat::expect_match(html, "rt-analyte_plot_host", fixed = TRUE)
  testthat::expect_match(html, "rt-result_table", fixed = TRUE)
  testthat::expect_match(html, "calibration")
  testthat::expect_match(html, "rt-calibration_model", fixed = TRUE)
  testthat::expect_match(html, "Linear (≥2 IS)", fixed = TRUE)
  testthat::expect_match(html, "Use observed mean RT (skip calibration)", fixed = TRUE)
  testthat::expect_false(grepl("btn-primary[^>]*>\\s*Use observed mean RT", html))
  testthat::expect_false(grepl("Ion Targets", html, fixed = TRUE))
  empty_html <- htmltools::renderTags(rt_processing_empty_ui())$html
  testthat::expect_false(grepl("Ion Targets", empty_html, fixed = TRUE))

  create_raw_file_import_batch(snapshot$root, "RT-QC visible")
  html_with_batch <- htmltools::renderTags(
    rt_processing_workspace_ui(function(id) paste0("rt-", id), snapshot)
  )$html
  testthat::expect_match(html_with_batch, "RT-QC visible", fixed = TRUE)
})

testthat::test_that("method LC form exposes shared LC switch", {
  html <- htmltools::renderTags(method_lc_ui(function(id) paste0("proj-", id), FALSE))$html
  testthat::expect_match(html, "proj-lc_shared_across_ion_modes", fixed = TRUE)
  testthat::expect_match(html, "Positive and negative share LC")
})

testthat::test_that("method MS form exposes per-mode adducts", {
  html <- htmltools::renderTags(ms_method_fields(function(id) paste0("proj-", id), "positive"))$html
  testthat::expect_match(html, "proj-positive_adducts", fixed = TRUE)
  testthat::expect_match(html, "[M+H]+", fixed = TRUE)
})

testthat::test_that("shared LC hides RT ion mode switch", {
  snapshot <- create_project(new_test_parent(), "RT UI shared", ion_modes = c("positive", "negative"))
  gradient <- data.frame(
    time_min = c(0, 10), mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95), flow_rate_ml_min = c(0.3, 0.3)
  )
  snapshot <- save_method_configuration(
    snapshot$root,
    list(column_name = "Test", mobile_phase_a = "Water", mobile_phase_b = "ACN",
         runtime_min = 10, lc_shared_across_ion_modes = 1),
    c("positive", "negative"),
    gradient,
    list(
      positive = list(instrument_model = "Test MS", acquisition_type = "DDA", ms1_min_mz = 50, ms1_max_mz = 1000),
      negative = list(instrument_model = "Test MS", acquisition_type = "DDA", ms1_min_mz = 50, ms1_max_mz = 1000)
    )
  )
  html <- htmltools::renderTags(rt_processing_workspace_ui(function(id) paste0("rt-", id), snapshot))$html
  testthat::expect_false(grepl("rt-mode_selector", html, fixed = TRUE))
  testthat::expect_match(html, "calibrated together")
})

testthat::test_that("raw-file import batches can be listed and renamed", {
  snapshot <- create_project(new_test_parent(), "RT batches list", ion_modes = "positive")
  batch_id <- create_raw_file_import_batch(snapshot$root, "Original batch")
  listed <- list_raw_file_import_batches(snapshot$root)
  testthat::expect_true(batch_id %in% listed$batch_id)
  testthat::expect_identical(listed$name[listed$batch_id == batch_id], "Original batch")
  rename_raw_file_import_batch(snapshot$root, batch_id, "Renamed batch", actor = "test")
  listed <- list_raw_file_import_batches(snapshot$root)
  testthat::expect_identical(listed$name[listed$batch_id == batch_id], "Renamed batch")
  testthat::expect_error(
    rename_raw_file_import_batch(snapshot$root, batch_id, "  ", actor = "test"),
    "cannot be empty"
  )
})

testthat::test_that("negative RT mode follows the batch that contains negative files", {
  snapshot <- create_project(new_test_parent(), "RT split modes", ion_modes = c("positive", "negative"))
  gradient <- data.frame(
    time_min = c(0, 10), mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95), flow_rate_ml_min = c(0.3, 0.3)
  )
  ms <- list(instrument_model = "Test MS", acquisition_type = "DDA", ms1_min_mz = 50, ms1_max_mz = 1000)
  save_method_configuration(
    snapshot$root,
    list(column_name = "Test", mobile_phase_a = "Water", mobile_phase_b = "ACN", runtime_min = 10),
    c("positive", "negative"), gradient,
    list(positive = ms, negative = ms)
  )
  compound_id <- commit_standard_record(snapshot$root, "Split-mode analyte")$compound_id
  conn <- db_connect_project(snapshot$root)
  DBI::dbExecute(
    conn, "UPDATE compounds SET molecular_formula = ?, monoisotopic_mass = ?, updated_at = ? WHERE compound_id = ?",
    params = list("C6H6O", 94.041865, utc_now(), compound_id)
  )
  DBI::dbDisconnect(conn)
  save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+")
  save_ion_targets(snapshot$root, "negative", compound_id, "[M-H]-")
  positive_source <- tempfile(fileext = ".mzML")
  negative_source <- tempfile(fileext = ".mzML")
  writeLines("<mzML>positive</mzML>", positive_source)
  writeLines("<mzML>negative</mzML>", negative_source)
  positive_batch <- create_raw_file_import_batch(snapshot$root, "Raw files")
  negative_batch <- create_raw_file_import_batch(snapshot$root, "Raw files")
  positive_file <- import_raw_file(snapshot$root, positive_source, "positive", import_batch_id = positive_batch, sample_name = "POS")
  negative_file <- import_raw_file(snapshot$root, negative_source, "negative", import_batch_id = negative_batch, sample_name = "NEG")
  save_raw_file_mapping(snapshot$root, positive_file$raw_file_id, compound_id)
  save_raw_file_mapping(snapshot$root, negative_file$raw_file_id, compound_id)
  create_raw_processing_run(snapshot$root, positive_file$raw_file_id)
  create_raw_processing_run(snapshot$root, negative_file$raw_file_id)
  add_accepted_rt_peak(snapshot$root, positive_file$raw_file_id, compound_id, 5.2)
  add_accepted_rt_peak(snapshot$root, negative_file$raw_file_id, compound_id, 5.4)
  mark_current_raw_processing_completed(snapshot$root, positive_file$raw_file_id)
  mark_current_raw_processing_completed(snapshot$root, negative_file$raw_file_id)
  batches <- list_raw_file_import_batches(snapshot$root)
  testthat::expect_identical(rt_batch_for_ion_mode(batches, negative_batch, "positive"), positive_batch)
  testthat::expect_identical(rt_batch_for_ion_mode(batches, positive_batch, "negative"), negative_batch)
  testthat::expect_identical(rt_batch_for_ion_mode(batches, negative_batch, "negative"), negative_batch)
  testthat::expect_equal(nrow(rt_compound_summaries(snapshot$root, "negative", positive_batch)), 0L)
  testthat::expect_equal(nrow(rt_compound_summaries(snapshot$root, "negative", negative_batch)), 1L)
  testthat::expect_match(rt_no_acceptance_message(batches, positive_batch, "negative"), "negative accepted EIC peaks", fixed = TRUE)
  html <- htmltools::renderTags(rt_processing_workspace_ui(function(id) paste0("rt-", id), snapshot))$html
  testthat::expect_match(html, "ESI+", fixed = TRUE)
  testthat::expect_match(html, "ESI-", fixed = TRUE)
})

testthat::test_that("rt_finite_reference_map keeps only named finite values", {
  testthat::expect_null(rt_finite_reference_map(NULL))
  testthat::expect_null(rt_finite_reference_map(list()))
  testthat::expect_null(rt_finite_reference_map(c(1.2)))
  testthat::expect_null(rt_finite_reference_map(list(a = "", b = "  ")))
  got <- rt_finite_reference_map(list(a = "2.0", b = "", c = "not-a-number", d = "8.1"))
  testthat::expect_equal(unname(got), c(2.0, 8.1))
  testthat::expect_identical(names(got), c("a", "d"))
})

testthat::test_that("rt_processing_ion_mode_arg is NULL when LC is shared", {
  snapshot <- list(
    method = list(lc_shared_across_ion_modes = 1L),
    ion_modes = c("positive", "negative")
  )
  testthat::expect_null(rt_processing_ion_mode_arg(snapshot, "positive"))
  snapshot$method$lc_shared_across_ion_modes <- 0L
  testthat::expect_identical(rt_processing_ion_mode_arg(snapshot, "negative"), "negative")
})

testthat::test_that("collect_ms_method_inputs includes adducts", {
  input <- list(
    positive_instrument_model = "Test MS",
    positive_adducts = c("[M+H]+", "[M+Na]+")
  )
  collected <- collect_ms_method_inputs(input, "positive")
  testthat::expect_identical(collected$adducts, c("[M+H]+", "[M+Na]+"))
  testthat::expect_identical(collected$instrument_model, "Test MS")
  testthat::expect_identical(collected$ion_mode, "positive")
})

testthat::test_that("RT calibration and analyte plots use 2D scatter/box traces, not bars or 3D", {
  calibration <- data.frame(
    observed_rt_min = c(2.2, 8.4),
    reference_rt_min = c(2.0, 8.0),
    preferred_name = c("IS-A", "IS-B"),
    stringsAsFactors = FALSE
  )
  unified <- data.frame(
    preferred_name = c("IS-A", "Analyte-C"),
    observed_rt_mean_min = c(2.2, 5.3),
    unified_rt_min = c(2.0, 5.05),
    observation_count = c(1L, 1L),
    is_internal_standard = c(1L, 0L),
    stringsAsFactors = FALSE
  )
  cal_built <- plotly::plotly_build(rt_calibration_plot(calibration))
  analyte_built <- plotly::plotly_build(rt_analyte_plot(unified))
  cal_types <- vapply(cal_built$x$data, function(tr) tr$type %||% "", character(1L))
  analyte_types <- vapply(analyte_built$x$data, function(tr) tr$type %||% "", character(1L))
  testthat::expect_true(all(cal_types %in% c("scatter", "scattergl")))
  testthat::expect_true(all(analyte_types %in% c("scatter", "scattergl", "box")))
  testthat::expect_true("box" %in% analyte_types)
  testthat::expect_false(any(c(cal_types, analyte_types) %in% c("bar", "scatter3d")))
})

testthat::test_that("IS calibration plot fit line follows the selected model", {
  calibration <- data.frame(
    observed_rt_min = c(2, 5, 9),
    reference_rt_min = c(2.2, 5.4, 8.8),
    preferred_name = c("IS-A", "IS-B", "IS-C"),
    stringsAsFactors = FALSE
  )
  fit_xy <- function(type) {
    built <- plotly::plotly_build(rt_calibration_plot(calibration, type))
    traces <- built$x$data
    line <- traces[[which(vapply(traces, function(tr) identical(tr$mode, "lines"), logical(1L)))[[1L]]]]
    list(x = as.numeric(unlist(line$x)), y = as.numeric(unlist(line$y)))
  }
  y_at <- function(xy, x) stats::approx(xy$x, xy$y, xout = x, rule = 2)$y
  shift_xy <- fit_xy("shift")
  linear_xy <- fit_xy("linear")
  piece_xy <- fit_xy("piecewise_linear")
  testthat::expect_false(isTRUE(all.equal(shift_xy$y, linear_xy$y)))
  testthat::expect_false(isTRUE(all.equal(linear_xy$y, piece_xy$y)))
  testthat::expect_false(isTRUE(all.equal(shift_xy$y, piece_xy$y)))
  testthat::expect_equal(
    y_at(shift_xy, 5),
    apply_rt_calibration(5, fit_rt_calibration(calibration$observed_rt_min, calibration$reference_rt_min, "shift"))
  )
  testthat::expect_equal(
    y_at(linear_xy, 5),
    apply_rt_calibration(5, fit_rt_calibration(calibration$observed_rt_min, calibration$reference_rt_min, "linear"))
  )
  testthat::expect_equal(
    y_at(piece_xy, 5),
    apply_rt_calibration(5, fit_rt_calibration(calibration$observed_rt_min, calibration$reference_rt_min, "piecewise_linear"))
  )
})

testthat::test_that("library spectrum selector labels include CE and unified RT", {
  row <- data.frame(
    ion_mode = "positive", adduct = "[M+H]+", unified_rt_min = 4.8, observed_rt_min = 5.0,
    collision_energy = 25, spectrum_type = "representative", stringsAsFactors = FALSE
  )
  label <- library_spectrum_choice_label(row)
  testthat::expect_match(label, "CE 25", fixed = TRUE)
  testthat::expect_match(label, "4.8")
  testthat::expect_false(grepl("5\\.0", label))
})

testthat::test_that("migration 016 adds batch RT and method adduct storage", {
  snapshot <- create_project(new_test_parent(), "RT batches schema", ion_modes = "positive")
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  method_cols <- DBI::dbGetQuery(conn, "PRAGMA table_info(method_configs)")$name
  testthat::expect_true("lc_shared_across_ion_modes" %in% method_cols)
  shared <- DBI::dbGetQuery(conn, "SELECT lc_shared_across_ion_modes FROM method_configs")
  testthat::expect_identical(as.integer(shared$lc_shared_across_ion_modes[[1L]]), 0L)
  ms_cols <- DBI::dbGetQuery(conn, "PRAGMA table_info(ms_methods)")$name
  testthat::expect_true("adducts_json" %in% ms_cols)
  run_cols <- DBI::dbGetQuery(conn, "PRAGMA table_info(rt_processing_runs)")$name
  testthat::expect_true("import_batch_fk" %in% run_cols)
  DBI::dbDisconnect(conn)
  on.exit(NULL, add = FALSE)

  committed <- commit_standard_record(snapshot$root, "Schema Compound")
  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  compound_fk <- DBI::dbGetQuery(
    conn,
    "SELECT id FROM compounds WHERE compound_id = ?",
    params = list(committed$compound_id)
  )$id[[1L]]
  now <- utc_now()
  testthat::expect_error(
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO rt_internal_standards(compound_fk, ion_mode, enabled, created_at, updated_at)",
        "VALUES (?, 'both', 1, ?, ?)"
      ),
      params = list(compound_fk, now, now)
    ),
    NA
  )
  testthat::expect_error(
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO rt_internal_standards(compound_fk, ion_mode, enabled, created_at, updated_at)",
        "VALUES (?, 'invalid', 1, ?, ?)"
      ),
      params = list(compound_fk, now, now)
    ),
    "CHECK constraint failed"
  )
})

testthat::test_that("migration 016 upgrades a locked 015 database", {
  schema_root <- file.path(getOption("mlb.app_root"), "inst", "schema")
  dir_015 <- tempfile("mlb-schema-001-015-")
  dir.create(dir_015)
  on.exit(unlink(dir_015, recursive = TRUE, force = TRUE), add = TRUE)
  src_files <- list.files(schema_root, pattern = "^[0-9]{3}_.+\\.sql$", full.names = TRUE)
  versions <- as.integer(substr(basename(src_files), 1L, 3L))
  copied <- file.copy(src_files[versions <= 15L], dir_015)
  testthat::expect_true(all(copied))
  testthat::expect_identical(sum(versions <= 15L), 15L)

  workdir <- tempfile("mlb-016-upgrade-")
  dir.create(workdir)
  on.exit(unlink(workdir, recursive = TRUE, force = TRUE), add = TRUE)
  db_path <- file.path(workdir, "project.sqlite")
  initialize_database(db_path, schema_dir = dir_015)

  conn <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbExecute(conn, "PRAGMA foreign_keys = ON")

  now <- utc_now()
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO projects(id, project_id, name, created_at, updated_at)",
      "VALUES (1, 'PRJTEST016UPG', 'Upgrade Lock', ?, ?)"
    ),
    params = list(now, now)
  )
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO method_configs(project_fk, version_number, status, created_at, updated_at)",
      "VALUES (1, 1, 'active', ?, ?)"
    ),
    params = list(now, now)
  )
  method_id <- DBI::dbGetQuery(conn, "SELECT id FROM method_configs WHERE project_fk = 1")$id[[1L]]
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO ms_methods(method_config_fk, ion_mode, created_at, updated_at)",
      "VALUES (?, 'positive', ?, ?)"
    ),
    params = list(method_id, now, now)
  )
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO compounds(compound_id, project_fk, preferred_name, created_at, updated_at)",
      "VALUES ('CMP000001', 1, 'Upgrade Compound', ?, ?)"
    ),
    params = list(now, now)
  )
  compound_fk <- DBI::dbGetQuery(conn, "SELECT id FROM compounds WHERE compound_id = 'CMP000001'")$id[[1L]]
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO rt_processing_runs(",
      "  rt_processing_run_id, project_fk, ion_mode, status, is_current,",
      "  calibration_type, is_count, analyte_count, parameter_json, created_by,",
      "  created_at, completed_at, updated_at",
      ") VALUES ('RTR00000001', 1, 'positive', 'completed', 1, 'shift', 1, 1, '{}', 'test', ?, ?, ?)"
    ),
    params = list(now, now, now)
  )
  run_fk <- DBI::dbGetQuery(
    conn,
    "SELECT id FROM rt_processing_runs WHERE rt_processing_run_id = 'RTR00000001'"
  )$id[[1L]]
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO rt_calibration_points(",
      "  processing_run_fk, compound_fk, reference_rt_min, observed_rt_min, residual_min, created_at",
      ") VALUES (?, ?, 2.0, 2.1, 0.1, ?)"
    ),
    params = list(run_fk, compound_fk, now)
  )
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO unified_retention_times(",
      "  unified_rt_id, processing_run_fk, compound_fk, ion_mode, reference_rt_min,",
      "  observed_rt_mean_min, unified_rt_min, observation_count, rt_sd_min,",
      "  is_internal_standard, created_at",
      ") VALUES ('URT00000001', ?, ?, 'positive', 2.0, 2.1, 2.0, 1, 0, 1, ?)"
    ),
    params = list(run_fk, compound_fk, now)
  )
  DBI::dbExecute(
    conn,
    "UPDATE projects SET method_locked = 1, method_locked_at = ?, updated_at = ? WHERE id = 1",
    params = list(now, now)
  )

  testthat::expect_no_error(apply_migrations(conn, schema_dir = schema_root))

  applied <- as.integer(DBI::dbGetQuery(conn, "SELECT version FROM schema_migrations")$version)
  testthat::expect_true(16L %in% applied)

  adducts <- DBI::dbGetQuery(conn, "SELECT adducts_json FROM ms_methods WHERE ion_mode = 'positive'")
  testthat::expect_identical(adducts$adducts_json[[1L]], '["[M+H]+"]')

  fks <- DBI::dbGetQuery(conn, "PRAGMA foreign_key_list(rt_calibration_points)")
  testthat::expect_identical(fks$table[fks$from == "processing_run_fk"][[1L]], "rt_processing_runs")

  leftover_names <- DBI::dbGetQuery(conn, "SELECT name FROM sqlite_master")$name
  testthat::expect_false(any(grepl("backup|_new", leftover_names)))

  testthat::expect_identical(
    DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM rt_calibration_points")$n[[1L]],
    1L
  )
  testthat::expect_identical(
    DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM unified_retention_times")$n[[1L]],
    1L
  )
  testthat::expect_identical(
    DBI::dbGetQuery(conn, "SELECT unified_rt_id FROM unified_retention_times")$unified_rt_id[[1L]],
    "URT00000001"
  )

  lock_trigger <- DBI::dbGetQuery(
    conn,
    "SELECT name FROM sqlite_master WHERE type = 'trigger' AND name = 'trg_ms_methods_update_locked'"
  )
  testthat::expect_equal(nrow(lock_trigger), 1L)
  testthat::expect_error(
    DBI::dbExecute(conn, "UPDATE ms_methods SET notes = 'blocked' WHERE ion_mode = 'positive'"),
    "Method configuration is locked"
  )
})

testthat::test_that("Library RT comes from the latest import batch even if an older batch is re-run", {
  fixture <- rt_processing_test_fixture()
  root <- fixture$snapshot$root
  batch_a <- fixture$import_batch_id

  save_rt_internal_standards(
    root, "positive",
    c(fixture$compound_ids$is_a, fixture$compound_ids$is_b),
    actor = "test"
  )
  save_rt_reference_rts(
    root, "positive",
    stats::setNames(
      c(2.0, 8.0),
      c(fixture$compound_ids$is_a, fixture$compound_ids$is_b)
    ),
    actor = "test"
  )
  run_rt_processing(root, batch_a, "positive", calibration_model = "linear", actor = "test")

  conn <- db_connect_project(root, read_only = TRUE)
  analyte_fk <- DBI::dbGetQuery(
    conn, "SELECT id FROM compounds WHERE compound_id = ?",
    params = list(fixture$compound_ids$analyte)
  )$id[[1L]]
  DBI::dbDisconnect(conn)

  first_rt <- current_unified_rt(root, analyte_fk, "positive")
  testthat::expect_true(is.finite(first_rt))

  raw_source_b <- tempfile(fileext = ".mzML")
  writeLines("<mzML batch-b />", raw_source_b)
  batch_b <- create_raw_file_import_batch(root, "RT-QC batch B")
  imported_b <- import_raw_file(
    root, raw_source_b, "positive",
    import_batch_id = batch_b, sample_name = "RT-QC-B"
  )

  conn <- db_connect_project(root)
  batch_a_created <- DBI::dbGetQuery(
    conn, "SELECT created_at FROM import_batches WHERE batch_id = ?",
    params = list(batch_a)
  )$created_at[[1L]]
  later <- format(
    as.POSIXct(sub("Z$", "", batch_a_created), format = "%Y-%m-%dT%H:%M:%S", tz = "UTC") + 2,
    tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ"
  )
  DBI::dbExecute(
    conn, "UPDATE import_batches SET created_at = ? WHERE batch_id = ?",
    params = list(later, batch_b)
  )
  DBI::dbDisconnect(conn)

  mapped_ids <- unlist(fixture$compound_ids, use.names = FALSE)
  save_raw_file_mapping(root, imported_b$raw_file_id, mapped_ids)
  create_raw_processing_run(root, imported_b$raw_file_id)
  add_accepted_rt_peak(root, imported_b$raw_file_id, fixture$compound_ids$is_a, 2.3)
  add_accepted_rt_peak(root, imported_b$raw_file_id, fixture$compound_ids$is_b, 8.5)
  add_accepted_rt_peak(root, imported_b$raw_file_id, fixture$compound_ids$analyte, 5.8)
  mark_current_raw_processing_completed(root, imported_b$raw_file_id, 3L)
  run_rt_processing(root, batch_b, "positive", calibration_model = "linear", actor = "test")

  run_rt_processing(root, batch_a, "positive", calibration_model = "linear", actor = "test")

  conn <- db_connect_project(root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  latest_run_batch <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT ib.batch_id FROM rt_processing_runs r",
      "JOIN import_batches ib ON ib.id = r.import_batch_fk",
      "ORDER BY r.id DESC LIMIT 1"
    )
  )$batch_id[[1L]]
  testthat::expect_identical(latest_run_batch, batch_a)

  second_expected <- apply_rt_calibration(5.8, fit_rt_calibration(c(2.3, 8.5), c(2.0, 8.0), "linear"))
  testthat::expect_false(isTRUE(all.equal(second_expected, first_rt)))
  testthat::expect_equal(
    current_unified_rt(root, analyte_fk, "positive"),
    second_expected,
    tolerance = 1e-10
  )
})

testthat::test_that("shared LC Library RT is the same from either ion mode", {
  fixture <- shared_lc_rt_processing_fixture()
  root <- fixture$snapshot$root
  save_rt_internal_standards(root, "positive", fixture$compound_ids$is_a, actor = "test")
  save_rt_reference_rts(
    root, "positive",
    stats::setNames(
      c(2.0, 5.0),
      c(fixture$compound_ids$is_a, fixture$compound_ids$analyte)
    ),
    actor = "test"
  )
  run_rt_processing(root, fixture$import_batch_id, calibration_model = "shift", actor = "test")

  conn <- db_connect_project(root, read_only = TRUE)
  analyte_fk <- DBI::dbGetQuery(
    conn, "SELECT id FROM compounds WHERE compound_id = ?",
    params = list(fixture$compound_ids$analyte)
  )$id[[1L]]
  stored <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT u.unified_rt_min, u.ion_mode FROM unified_retention_times u",
      "JOIN rt_processing_runs r ON r.id = u.processing_run_fk",
      "WHERE u.compound_fk = ? AND r.is_current = 1 AND r.status = 'completed'"
    ),
    params = list(analyte_fk)
  )
  DBI::dbDisconnect(conn)
  testthat::expect_identical(stored$ion_mode[[1L]], "both")
  expected <- stored$unified_rt_min[[1L]]
  testthat::expect_true(is.finite(expected))

  testthat::expect_equal(current_unified_rt(root, analyte_fk, "positive"), expected, tolerance = 1e-10)
  testthat::expect_equal(current_unified_rt(root, analyte_fk, "negative"), expected, tolerance = 1e-10)
})

testthat::test_that("migration 017 keeps existing RT runs and allows identity", {
  schema_root <- file.path(getOption("mlb.app_root"), "inst", "schema")
  dir_016 <- tempfile("mlb-schema-001-016-")
  dir.create(dir_016)
  on.exit(unlink(dir_016, recursive = TRUE, force = TRUE), add = TRUE)
  src_files <- list.files(schema_root, pattern = "^[0-9]{3}_.+\\.sql$", full.names = TRUE)
  versions <- as.integer(substr(basename(src_files), 1L, 3L))
  copied <- file.copy(src_files[versions <= 16L], dir_016)
  testthat::expect_true(all(copied))
  testthat::expect_identical(sum(versions <= 16L), 16L)

  workdir <- tempfile("mlb-017-upgrade-")
  dir.create(workdir)
  on.exit(unlink(workdir, recursive = TRUE, force = TRUE), add = TRUE)
  db_path <- file.path(workdir, "project.sqlite")
  initialize_database(db_path, schema_dir = dir_016)

  conn <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbExecute(conn, "PRAGMA foreign_keys = ON")
  now <- utc_now()
  DBI::dbExecute(
    conn,
    "INSERT INTO projects(id, project_id, name, created_at, updated_at) VALUES (1, 'PRJTEST017UPG', 'Upgrade 017', ?, ?)",
    params = list(now, now)
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO method_configs(project_fk, version_number, status, created_at, updated_at) VALUES (1, 1, 'active', ?, ?)",
    params = list(now, now)
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO compounds(compound_id, project_fk, preferred_name, created_at, updated_at) VALUES ('CMP000001', 1, 'Upgrade Compound', ?, ?)",
    params = list(now, now)
  )
  compound_fk <- DBI::dbGetQuery(conn, "SELECT id FROM compounds WHERE compound_id = 'CMP000001'")$id[[1L]]
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO rt_processing_runs(",
      "rt_processing_run_id, project_fk, import_batch_fk, ion_mode, status, is_current,",
      "calibration_type, is_count, analyte_count, parameter_json, created_by,",
      "created_at, completed_at, updated_at",
      ") VALUES ('RTR00000017', 1, NULL, 'positive', 'completed', 1, 'shift', 1, 1, '{}', 'test', ?, ?, ?)"
    ),
    params = list(now, now, now)
  )
  run_fk <- DBI::dbGetQuery(
    conn, "SELECT id FROM rt_processing_runs WHERE rt_processing_run_id = 'RTR00000017'"
  )$id[[1L]]
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO rt_calibration_points(",
      "processing_run_fk, compound_fk, reference_rt_min, observed_rt_min, residual_min, created_at",
      ") VALUES (?, ?, 2.0, 2.2, -0.2, ?)"
    ),
    params = list(run_fk, compound_fk, now)
  )
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO unified_retention_times(",
      "unified_rt_id, processing_run_fk, compound_fk, ion_mode, reference_rt_min,",
      "observed_rt_mean_min, unified_rt_min, observation_count, rt_sd_min,",
      "is_internal_standard, created_at",
      ") VALUES ('URT00000017', ?, ?, 'positive', 2.0, 2.2, 2.0, 1, NULL, 1, ?)"
    ),
    params = list(run_fk, compound_fk, now)
  )

  testthat::expect_no_error(apply_migrations(conn, schema_dir = schema_root))
  applied <- as.integer(DBI::dbGetQuery(conn, "SELECT version FROM schema_migrations")$version)
  testthat::expect_true(17L %in% applied)
  testthat::expect_identical(
    DBI::dbGetQuery(conn, "SELECT calibration_type FROM rt_processing_runs")$calibration_type[[1L]],
    "shift"
  )
  testthat::expect_identical(
    DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM rt_calibration_points")$n[[1L]],
    1L
  )
  testthat::expect_no_error(DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO rt_processing_runs(",
      "rt_processing_run_id, project_fk, ion_mode, status, is_current,",
      "calibration_type, is_count, analyte_count, parameter_json, created_by,",
      "created_at, completed_at, updated_at",
      ") VALUES ('RTR00000018', 1, 'positive', 'completed', 0, 'identity', 0, 1, '{}', 'test', ?, ?, ?)"
    ),
    params = list(now, now, now)
  ))
  leftover <- DBI::dbGetQuery(conn, "SELECT name FROM sqlite_master")$name
  testthat::expect_false(any(grepl("backup|_new", leftover)))
})

testthat::test_that("run_rt_processing rejects a missing or underpowered model", {
  fixture <- rt_processing_test_fixture()
  root <- fixture$snapshot$root
  batch_id <- fixture$import_batch_id
  save_rt_internal_standards(root, "positive", unlist(fixture$compound_ids[c("is_a", "is_b")], use.names = FALSE), actor = "test")
  save_rt_reference_rts(
    root, "positive",
    stats::setNames(c(2.0, 8.0), unlist(fixture$compound_ids[c("is_a", "is_b")], use.names = FALSE)),
    actor = "test"
  )
  testthat::expect_error(
    run_rt_processing(root, batch_id, "positive", actor = "test"),
    "Select a calibration model"
  )
  testthat::expect_error(
    run_rt_processing(root, batch_id, "positive", calibration_model = "piecewise_linear", actor = "test"),
    "Piecewise linear needs at least 3 internal standards"
  )
  conn <- db_connect_project(root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  n_run <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM rt_processing_runs")$n[[1L]]
  testthat::expect_identical(n_run, 0L)
})

testthat::test_that("identity RT keeps observed means and does not clear internal standards", {
  fixture <- rt_processing_test_fixture()
  root <- fixture$snapshot$root
  batch_id <- fixture$import_batch_id
  is_ids <- unlist(fixture$compound_ids[c("is_a", "is_b")], use.names = FALSE)
  save_rt_internal_standards(root, "positive", is_ids, actor = "test")
  save_rt_reference_rts(root, "positive", stats::setNames(c(2.0, 8.0), is_ids), actor = "test")

  result <- run_rt_identity(root, batch_id, "positive", actor = "test")
  testthat::expect_identical(result$calibration_type, "identity")
  testthat::expect_identical(result$is_count, 0L)
  testthat::expect_identical(result$analyte_count, 1L)

  stored <- rt_processing_result(root, "positive", batch_id)
  testthat::expect_identical(nrow(stored$calibration), 0L)
  analyte <- stored$unified[stored$unified$compound_id == fixture$compound_ids$analyte, , drop = FALSE]
  testthat::expect_equal(analyte$unified_rt_min, analyte$observed_rt_mean_min)
  testthat::expect_equal(analyte$observed_rt_mean_min, 5.3)
  is_rows <- stored$unified[stored$unified$is_internal_standard == 1L, , drop = FALSE]
  testthat::expect_identical(nrow(is_rows), 2L)
  testthat::expect_equal(is_rows$unified_rt_min, is_rows$observed_rt_mean_min)

  conn <- db_connect_project(root, read_only = TRUE)
  enabled <- DBI::dbGetQuery(
    conn,
    "SELECT COUNT(*) AS n FROM rt_internal_standards WHERE enabled = 1 AND deleted_at IS NULL"
  )$n[[1L]]
  DBI::dbDisconnect(conn)
  testthat::expect_identical(enabled, 2L)
  params <- jsonlite::fromJSON(stored$run$parameter_json[[1L]])
  testthat::expect_identical(params$model_type, "identity")
  testthat::expect_identical(length(params$internal_standards), 0L)

  calibrated <- run_rt_processing(root, batch_id, "positive", calibration_model = "linear", actor = "test")
  testthat::expect_identical(calibrated$calibration_type, "linear")
  conn <- db_connect_project(root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  current <- DBI::dbGetQuery(
    conn,
    "SELECT calibration_type, is_current FROM rt_processing_runs ORDER BY id"
  )
  testthat::expect_identical(current$calibration_type, c("identity", "linear"))
  testthat::expect_identical(as.integer(current$is_current), c(0L, 1L))
})

testthat::test_that("analyte plot uses adaptive pure-time windows, replicate deviations, and omits internal standards", {
  testthat::expect_identical(rt_adaptive_bin_count(3L), 1L)
  testthat::expect_identical(rt_adaptive_bin_count(12L), 2L)
  testthat::expect_identical(rt_adaptive_bin_count(30L), 3L)
  testthat::expect_identical(rt_adaptive_bin_count(100L), 4L)
  testthat::expect_identical(rt_adaptive_bin_count(168L), 5L)

  large_bins <- rt_adaptive_time_bins(seq(0.52, 10.45, length.out = 160L))
  testthat::expect_identical(length(large_bins$labels), 5L)
  testthat::expect_true(all(grepl("^[0-9]+\\.[0-9]+–[0-9]+\\.[0-9]+ min$", large_bins$labels)))
  testthat::expect_false(any(grepl("polar|early|mid|late", large_bins$labels, ignore.case = TRUE)))

  unified <- data.frame(
    compound_id = c("CMP_LATE", "CMP_IS", "CMP_EARLY"),
    preferred_name = c("Late analyte", "IS-A", "Early analyte"),
    observed_rt_mean_min = c(9.0, 2.2, 3.0),
    unified_rt_min = c(8.5, 2.0, 2.8),
    observation_count = c(2L, 2L, 2L),
    is_internal_standard = c(0L, 1L, 0L),
    stringsAsFactors = FALSE
  )
  observations <- data.frame(
    compound_id = c("CMP_EARLY", "CMP_EARLY", "CMP_LATE", "CMP_LATE", "CMP_IS", "CMP_IS"),
    preferred_name = c("Early analyte", "Early analyte", "Late analyte", "Late analyte", "IS-A", "IS-A"),
    observed_rt_min = c(2.95, 3.05, 8.90, 9.10, 2.18, 2.22),
    sample_name = c("Mix1_CE20", "Mix1_CE40", "Mix1_CE20", "Mix1_CE40", "Mix1_CE20", "Mix1_CE40"),
    adduct = rep("[M+H]+", 6L),
    is_internal_standard = c(0L, 0L, 0L, 0L, 1L, 1L),
    stringsAsFactors = FALSE
  )
  built <- plotly::plotly_build(rt_analyte_plot(unified, observations))
  box_trace <- built$x$data[[2]]
  pts_trace <- built$x$data[[3]]
  testthat::expect_identical(box_trace$type, "box")
  testthat::expect_equal(as.numeric(pts_trace$y), c(-0.05, 0.05, -0.10, 0.10))
  testthat::expect_true(all(grepl("Early analyte|Late analyte", as.character(pts_trace$text))))
  testthat::expect_false(any(grepl("IS-A", as.character(pts_trace$text))))
  tick_labels <- as.character(built$x$layout$xaxis$ticktext)
  testthat::expect_identical(length(tick_labels), 1L)
  testthat::expect_false(any(grepl("polar|early|mid|late", tick_labels, ignore.case = TRUE)))
  x_title <- built$x$layout$xaxis$title
  if (is.list(x_title)) x_title <- x_title$text
  y_title <- built$x$layout$yaxis$title
  if (is.list(y_title)) y_title <- y_title$text
  testthat::expect_identical(as.character(x_title), "Retention Time Window (Unified RT)")
  testthat::expect_identical(as.character(y_title), "Observed − Compound Mean RT (min)")
  empty <- plotly::plotly_build(rt_analyte_plot(unified[unified$is_internal_standard == 1L, , drop = FALSE]))
  testthat::expect_true(any(grepl("No analytes", unlist(empty$x$layout$annotations))))
  identity_plot <- plotly::plotly_build(rt_calibration_plot(data.frame(), calibration_type = "identity"))
  testthat::expect_true(any(grepl("No internal-standard calibration this time", unlist(identity_plot$x$layout$annotations))))
  testthat::expect_identical(rt_analyte_plot_height(0L), 360L)
  testthat::expect_identical(rt_analyte_plot_height(150L), 360L)
})

testthat::test_that("persisting RT edits does nothing when the checkbox payload is still NULL", {
  fixture <- rt_processing_test_fixture()
  root <- fixture$snapshot$root
  is_ids <- unlist(fixture$compound_ids[c("is_a", "is_b")], use.names = FALSE)
  save_rt_internal_standards(root, "positive", is_ids, actor = "test")
  rt_persist_table_edits(root, "positive", checked_ids = NULL, ref_map = NULL, actor = "test")
  conn <- db_connect_project(root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  enabled <- DBI::dbGetQuery(
    conn,
    "SELECT COUNT(*) AS n FROM rt_internal_standards WHERE enabled = 1 AND deleted_at IS NULL"
  )$n[[1L]]
  testthat::expect_identical(enabled, 2L)
})

