eic_review_test_project <- function(name = "EIC review") {
  snapshot <- create_project(new_test_parent(), name, ion_modes = "positive")
  gradient <- data.frame(
    time_min = c(0, 18), mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95), flow_rate_ml_min = c(0.3, 0.3)
  )
  save_method_configuration(
    snapshot$root,
    list(column_name = "Test", mobile_phase_a = "Water", mobile_phase_b = "ACN", runtime_min = 18),
    "positive", gradient,
    list(positive = list(instrument_model = "Test MS", acquisition_type = "DDA", ms1_min_mz = 50, ms1_max_mz = 1000))
  )
}

eic_review_test_compound <- function(project_root, name, formula, mass) {
  compound_id <- commit_standard_record(project_root, name)$compound_id
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbExecute(
    conn,
    "UPDATE compounds SET molecular_formula = ?, monoisotopic_mass = ?, updated_at = ? WHERE compound_id = ?",
    params = list(formula, mass, utc_now(), compound_id)
  )
  compound_id
}

eic_review_test_fixture <- function(adducts = "[M+H]+", candidate_adduct = adducts[[1L]], with_ms2 = TRUE) {
  snapshot <- eic_review_test_project("EIC review")
  compound_id <- eic_review_test_compound(snapshot$root, "Caffeine", "C8H10N4O2", 194.080376)
  save_ion_targets(snapshot$root, "positive", compound_id, adducts, stats::setNames(5.2, compound_id))
  source_file <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", source_file)
  imported <- import_raw_file(snapshot$root, source_file, "positive", sample_name = "QC-pos")
  save_raw_file_mapping(snapshot$root, imported$raw_file_id, compound_id)
  run_id <- create_raw_processing_run(snapshot$root, imported$raw_file_id)

  conn <- db_connect_project(snapshot$root)
  now <- utc_now()
  raw_fk <- DBI::dbGetQuery(conn, "SELECT id FROM raw_files WHERE raw_file_id = ?", params = list(imported$raw_file_id))$id[[1L]]
  run_fk <- DBI::dbGetQuery(conn, "SELECT id FROM raw_processing_runs WHERE processing_run_id = ?", params = list(run_id))$id[[1L]]
  mapping_fk <- DBI::dbGetQuery(conn, "SELECT id FROM raw_file_compound_mappings WHERE raw_file_fk = ? AND deleted_at IS NULL", params = list(raw_fk))$id[[1L]]
  targets <- DBI::dbGetQuery(
    conn,
    "SELECT id, ion_target_id, adduct, theoretical_mz FROM ion_targets WHERE compound_fk = (SELECT id FROM compounds WHERE compound_id = ?)",
    params = list(compound_id)
  )
  target <- targets[targets$adduct == candidate_adduct, , drop = FALSE]
  stopifnot(nrow(target) == 1L)
  peak_id <- next_public_id(conn, "DETECTED_PEAK")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO detected_chrom_peaks(",
      "detected_peak_id, processing_run_fk, raw_file_fk, xcms_peak_index, mz, mz_min, mz_max,",
      "apex_rt_min, rt_min, rt_max, peak_area, baseline_corrected_area, apex_intensity, signal_to_noise,",
      "peak_width_sec, gaussian_fit, quality_score, quality_status, created_at)",
      "VALUES (?, ?, ?, 1, ?, ?, ?, 5.21, 5.15, 5.27, 120000, 110000, 45000, 18, 7.2, 0.95, 0.92, 'qualified', ?)"
    ),
    params = list(peak_id, run_fk, raw_fk, target$theoretical_mz[[1L]] + 0.0001,
                  target$theoretical_mz[[1L]] - 0.001, target$theoretical_mz[[1L]] + 0.001, now)
  )
  peak_fk <- DBI::dbGetQuery(conn, "SELECT id FROM detected_chrom_peaks WHERE detected_peak_id = ?", params = list(peak_id))$id[[1L]]
  candidate_id <- next_public_id(conn, "PEAK_CANDIDATE")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO ion_peak_candidate_matches(",
      "candidate_match_id, processing_run_fk, mapping_fk, detected_peak_fk, ion_target_fk, reference_rt_min,",
      "mass_error_ppm, rt_error_min, match_strategy, candidate_rank, match_score, created_at)",
      "VALUES (?, ?, ?, ?, ?, 5.2, 0.51, 0.01, 'mz_and_rt', 1, 0.96, ?)"
    ),
    params = list(candidate_id, run_fk, mapping_fk, peak_fk, target$id[[1L]], now)
  )
  if (isTRUE(with_ms2)) {
    candidate_fk <- DBI::dbGetQuery(conn, "SELECT id FROM ion_peak_candidate_matches WHERE candidate_match_id = ?", params = list(candidate_id))$id[[1L]]
    spectrum_id <- next_public_id(conn, "SOURCE_MS2")
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO source_ms2_spectra(source_spectrum_id, processing_run_fk, raw_file_fk, scan_index,",
        "native_spectrum_id, precursor_mz, precursor_charge, precursor_intensity, retention_time_min,",
        "collision_energy, total_ion_current, base_peak_intensity, created_at)",
        "VALUES (?, ?, ?, 2, 'scan=2', ?, 1, 25000, 5.22, 25, 90000, 40000, ?)"
      ),
      params = list(spectrum_id, run_fk, raw_fk, target$theoretical_mz[[1L]], now)
    )
    spectrum_fk <- DBI::dbGetQuery(conn, "SELECT id FROM source_ms2_spectra WHERE source_spectrum_id = ?", params = list(spectrum_id))$id[[1L]]
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO peak_ms2_associations(candidate_match_fk, source_ms2_fk, precursor_error_ppm,",
        "rt_distance_min, association_score, is_primary, created_at) VALUES (?, ?, 0.5, 0.01, 0.95, 1, ?)"
      ),
      params = list(candidate_fk, spectrum_fk, now)
    )
  }
  DBI::dbExecute(
    conn,
    "UPDATE raw_processing_runs SET status = 'completed', detected_peak_count = 1, qualified_peak_count = 1, candidate_match_count = 1, candidate_with_ms2_count = ?, completed_at = ?, updated_at = ? WHERE id = ?",
    params = list(if (isTRUE(with_ms2)) 1L else 0L, now, now, run_fk)
  )
  DBI::dbDisconnect(conn)
  list(
    snapshot = snapshot,
    compound_id = compound_id,
    ion_target_id = target$ion_target_id[[1L]],
    ion_target_ids = stats::setNames(targets$ion_target_id, targets$adduct),
    candidate_match_id = candidate_id
  )
}

testthat::test_that("EIC review migration creates persistent decision tables", {
  snapshot <- create_project(new_test_parent(), "EIC schema", ion_modes = "positive")
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  testthat::expect_true(all(c("eic_candidate_reviews", "ion_target_reviews") %in% DBI::dbListTables(conn)))
  sequences <- DBI::dbGetQuery(conn, "SELECT entity_type FROM id_sequences WHERE entity_type IN ('EIC_CANDIDATE_REVIEW', 'ION_TARGET_REVIEW')")$entity_type
  testthat::expect_setequal(sequences, c("EIC_CANDIDATE_REVIEW", "ION_TARGET_REVIEW"))
})

testthat::test_that("RMassBank preview modes are limited to supported adducts", {
  testthat::expect_identical(rmassbank_mode_for_adduct("positive", "[M+H]+"), "pH")
  testthat::expect_identical(rmassbank_mode_for_adduct("negative", "[M-H]-"), "mH")
  testthat::expect_identical(rmassbank_mode_for_adduct("positive", "[M+NH4]+"), "pNH4")
  testthat::expect_identical(rmassbank_mode_for_adduct("positive", "[M+K]+"), "pK")
  testthat::expect_identical(rmassbank_mode_for_adduct("negative", "[M+Cl]-"), "mCl")
  testthat::expect_identical(rmassbank_mode_for_adduct("negative", "[M+CHO2]-"), "mFA")
  testthat::expect_identical(rmassbank_mode_for_adduct("negative", "[M+C2H3O2]-"), "mAc")
  testthat::expect_true(is.na(rmassbank_mode_for_adduct("positive", "[M+H2O+H]+")))
})

testthat::test_that("EIC metabolite table restore stays on the current page", {
  compounds <- data.frame(compound_id = sprintf("CMP%06d", 1:30), stringsAsFactors = FALSE)
  restored <- eic_restore_table_state(compounds, saved_start = 12L, saved_id = "CMP000015", page_length = 12L)
  testthat::expect_identical(restored$start, 12L)
  testthat::expect_identical(restored$selected, 15L)
  clipped <- eic_restore_table_state(compounds[1:10, , drop = FALSE], saved_start = 24L, saved_id = "CMP000015", page_length = 12L)
  testthat::expect_identical(clipped$start, 0L)
  testthat::expect_identical(clipped$selected, integer())
})

testthat::test_that("EIC review workspace is mode and metabolite aware", {
  fixture <- eic_review_test_fixture()
  workspace <- eic_review_workspace(fixture$snapshot$root, "positive")
  testthat::expect_identical(workspace$summary$compounds, 1L)
  testthat::expect_identical(workspace$compounds$compound_id, fixture$compound_id)
  testthat::expect_identical(workspace$compounds$candidate_count, 1L)
  testthat::expect_identical(workspace$targets$review_status, "needs_review")
  candidates <- eic_review_candidates(fixture$snapshot$root, fixture$ion_target_id)
  testthat::expect_identical(candidates$candidate_match_id, fixture$candidate_match_id)
  testthat::expect_identical(candidates$decision, "undecided")
})

testthat::test_that("combined EIC review aggregates candidates across ion modes", {
  fixture <- eic_review_test_fixture()
  combined <- eic_review_workspace_combined(fixture$snapshot$root, c("positive", "negative"))
  testthat::expect_identical(combined$compounds$compound_id, fixture$compound_id)
  testthat::expect_identical(combined$compounds$ion_modes, "ESI+")
  candidates <- eic_review_compound_candidates(fixture$snapshot$root, fixture$compound_id)
  testthat::expect_identical(candidates$candidate_label, "P01")
  testthat::expect_true(all(c("ion_mode", "adduct", "theoretical_mz", "mz", "mass_delta_mda", "ms2_count") %in% names(candidates)))
})

testthat::test_that("candidates without Source MS2 do not enter EIC review", {
  fixture <- eic_review_test_fixture(with_ms2 = FALSE)
  workspace <- eic_review_workspace_combined(fixture$snapshot$root, "positive")
  testthat::expect_identical(workspace$compounds$candidate_count, 0L)
  testthat::expect_identical(workspace$compounds$candidates_with_ms2, 0L)
  testthat::expect_identical(workspace$compounds$review_status, "no_ms2_candidate")
  testthat::expect_identical(eic_review_status_label("no_ms2_candidate"), "Matched peaks, but no MS2 candidate")
  testthat::expect_equal(nrow(eic_review_compound_candidates(fixture$snapshot$root, fixture$compound_id)), 0L)
  testthat::expect_equal(nrow(eic_review_candidates(fixture$snapshot$root, fixture$ion_target_id)), 0L)
})

testthat::test_that("recommendation requires EIC quality, signal and MS2 explainability", {
  good <- eic_candidate_recommendation_rule("qualified", 0.9, 25, 1, 35, 70)
  testthat::expect_true(good$recommended)
  no_ms2 <- eic_candidate_recommendation_rule("qualified", 0.9, 25, 0, NA_real_, NA_real_)
  testthat::expect_false(no_ms2$recommended)
  testthat::expect_match(no_ms2$reason, "No Source MS2", fixed = TRUE)
  weak_explanation <- eic_candidate_recommendation_rule("qualified", 0.9, 25, 1, 10, 30)
  testthat::expect_false(weak_explanation$recommended)
  testthat::expect_match(weak_explanation$reason, "MS2 peak-count explanation too low", fixed = TRUE)
})

testthat::test_that("compound status is not overwritten by a secondary target without candidates", {
  fixture <- eic_review_test_fixture(c("[M+H]+", "[M+NH4]+"), "[M+H]+")
  save_eic_candidate_reviews(fixture$snapshot$root, fixture$candidate_match_id, "accepted", actor = "test")
  workspace <- eic_review_workspace(fixture$snapshot$root, "positive")

  testthat::expect_identical(workspace$compounds$review_status, "accepted")
  testthat::expect_identical(workspace$compounds$candidate_count, 1L)
  testthat::expect_identical(sum(workspace$targets$review_status == "no_candidate"), 1L)
})

testthat::test_that("compound status distinguishes partial acceptance from wholly pending review", {
  testthat::expect_identical(
    eic_review_compound_status(c("accepted", "needs_review")),
    "partially_accepted"
  )
  testthat::expect_identical(eic_review_status_label("partially_accepted"), "Partially accepted, still in review")
})

testthat::test_that("the most actionable Ion Target is selected first within a compound", {
  fixture <- eic_review_test_fixture(c("[M+H]+", "[M+NH4]+"), "[M+NH4]+")
  workspace <- eic_review_workspace(fixture$snapshot$root, "positive")
  ordered <- eic_review_order_targets(workspace$targets)

  testthat::expect_identical(workspace$compounds$candidate_count, 1L)
  testthat::expect_identical(workspace$compounds$candidates_with_ms2, 1L)
  testthat::expect_identical(ordered$adduct[[1L]], "[M+NH4]+")
  testthat::expect_identical(ordered$review_status[[1L]], "needs_review")
  testthat::expect_identical(ordered$candidate_count[[1L]], 1L)
})

testthat::test_that("EIC candidate reviews allow Accept MS2-only without changing accepted RT&MS2", {
  snapshot <- create_project(new_test_parent(), "EIC ms2-only schema", ion_modes = "positive")
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  sql <- DBI::dbGetQuery(conn, "SELECT sql FROM sqlite_master WHERE type = 'table' AND name = 'eic_candidate_reviews'")$sql
  testthat::expect_match(sql, "accepted_ms2_only", fixed = TRUE)
  testthat::expect_match(sql, "'accepted'", fixed = TRUE)
})

testthat::test_that("candidate decision choices split Accept RT&MS2 from Accept MS2-only", {
  testthat::expect_identical(
    eic_candidate_decision_choices(),
    c(
      "Undecided" = "undecided",
      "Accept RT&MS2" = "accepted",
      "Accept MS2-only" = "accepted_ms2_only",
      "Reject" = "rejected"
    )
  )
  testthat::expect_identical(eic_candidate_decision_label("accepted"), "Accept RT&MS2")
  testthat::expect_identical(eic_candidate_decision_label("accepted_ms2_only"), "Accept MS2-only")
  collected <- eic_collect_candidate_decisions(
    c("C1", "C2", "C3", "C4"),
    c("accepted", "accepted_ms2_only", "rejected", "undecided"),
    c("", "", "poor_peak_shape", "")
  )
  testthat::expect_identical(collected$accepted_ids, "C1")
  testthat::expect_identical(collected$ms2_only_ids, "C2")
  testthat::expect_identical(collected$explicit_rejections, c(C3 = "poor_peak_shape"))
})

testthat::test_that("Accept MS2-only persists and still completes Ion Target review", {
  fixture <- eic_review_test_fixture()
  save_eic_candidate_reviews(
    fixture$snapshot$root, fixture$candidate_match_id, "accepted_ms2_only",
    note = "keep spectrum only", actor = "test"
  )
  accepted <- eic_review_candidates(fixture$snapshot$root, fixture$ion_target_id)
  testthat::expect_identical(accepted$decision, "accepted_ms2_only")
  workspace <- eic_review_workspace(fixture$snapshot$root, "positive")
  testthat::expect_identical(workspace$targets$review_status, "accepted")
  testthat::expect_identical(workspace$compounds$review_status, "accepted")
})

testthat::test_that("finishing a compound keeps Accept MS2-only and only marks undecided as not-selected", {
  fixture <- eic_review_test_fixture()
  save_eic_candidate_reviews(
    fixture$snapshot$root, fixture$candidate_match_id, "accepted_ms2_only", actor = "test"
  )
  result <- finish_eic_compound_review(fixture$snapshot$root, "positive", fixture$compound_id, actor = "test")
  testthat::expect_equal(result$not_selected, 0L)
  kept <- eic_review_candidates(fixture$snapshot$root, fixture$ion_target_id)
  testthat::expect_identical(kept$decision, "accepted_ms2_only")
})

testthat::test_that("finish_eic_target_review can persist Accept MS2-only", {
  fixture <- eic_review_test_fixture()
  result <- finish_eic_target_review(
    fixture$snapshot$root, fixture$ion_target_id,
    ms2_only_ids = fixture$candidate_match_id, actor = "test"
  )
  testthat::expect_equal(result$accepted, 0L)
  testthat::expect_equal(result$accepted_ms2_only, 1L)
  testthat::expect_equal(result$not_selected, 0L)
  testthat::expect_identical(
    eic_review_candidates(fixture$snapshot$root, fixture$ion_target_id)$decision,
    "accepted_ms2_only"
  )
})

testthat::test_that("candidate Accept and Reject decisions persist with RT snapshots", {
  fixture <- eic_review_test_fixture()
  save_eic_candidate_reviews(fixture$snapshot$root, fixture$candidate_match_id, "accepted", note = "good peak", actor = "test")
  accepted <- eic_review_candidates(fixture$snapshot$root, fixture$ion_target_id)
  testthat::expect_identical(accepted$decision, "accepted")
  testthat::expect_identical(eic_review_workspace(fixture$snapshot$root, "positive")$targets$review_status, "accepted")

  testthat::expect_error(
    save_eic_candidate_reviews(fixture$snapshot$root, fixture$candidate_match_id, "rejected", actor = "test"),
    "Choose a reason"
  )
  save_eic_candidate_reviews(
    fixture$snapshot$root, fixture$candidate_match_id, "rejected",
    rejection_reason = "poor_peak_shape", note = "split peak", actor = "test"
  )
  rejected <- eic_review_candidates(fixture$snapshot$root, fixture$ion_target_id)
  testthat::expect_identical(rejected$decision, "rejected")
  testthat::expect_identical(rejected$rejection_reason, "poor_peak_shape")
  conn <- db_connect_project(fixture$snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  review <- DBI::dbGetQuery(conn, "SELECT observed_rt_min, observed_peak_rt_min, observed_peak_rt_max FROM eic_candidate_reviews")
  testthat::expect_equal(review$observed_rt_min, 5.21)
  testthat::expect_equal(review$observed_peak_rt_min, 5.15)
  testthat::expect_equal(review$observed_peak_rt_max, 5.27)
})

testthat::test_that("finishing an Ion Target distinguishes accepted and not-selected candidates", {
  fixture <- eic_review_test_fixture()
  result <- finish_eic_target_review(fixture$snapshot$root, fixture$ion_target_id, actor = "test")
  testthat::expect_equal(result$accepted, 0L)
  testthat::expect_equal(result$not_selected, 1L)
  target <- eic_review_candidates(fixture$snapshot$root, fixture$ion_target_id)
  testthat::expect_identical(target$decision, "rejected")
  testthat::expect_identical(target$rejection_reason, "not_selected")
  testthat::expect_identical(eic_review_workspace(fixture$snapshot$root, "positive")$targets$review_status, "not_selected")

  fixture2 <- eic_review_test_fixture()
  result2 <- finish_eic_target_review(
    fixture2$snapshot$root, fixture2$ion_target_id,
    accepted_ids = fixture2$candidate_match_id, actor = "test"
  )
  testthat::expect_equal(result2$accepted, 1L)
  testthat::expect_equal(result2$not_selected, 0L)
  testthat::expect_identical(eic_review_workspace(fixture2$snapshot$root, "positive")$targets$review_status, "accepted")
})

testthat::test_that("finishing a compound marks unresolved candidates as not-selected", {
  fixture <- eic_review_test_fixture()
  result <- finish_eic_compound_review(fixture$snapshot$root, "positive", fixture$compound_id, actor = "test")
  testthat::expect_equal(result$not_selected, 1L)
  testthat::expect_identical(eic_review_workspace(fixture$snapshot$root, "positive")$compounds$review_status, "not_selected")
})

testthat::test_that("Ion Target can be explicitly marked not detected", {
  fixture <- eic_review_test_fixture()
  conn <- db_connect_project(fixture$snapshot$root)
  DBI::dbExecute(conn, "DELETE FROM ion_peak_candidate_matches WHERE candidate_match_id = ?", params = list(fixture$candidate_match_id))
  DBI::dbDisconnect(conn)
  save_ion_target_review_status(fixture$snapshot$root, fixture$ion_target_id, "not_detected", "No useful peak", "test")
  target <- eic_review_workspace(fixture$snapshot$root, "positive")$targets
  testthat::expect_identical(target$review_status, "not_detected")
  testthat::expect_identical(target$target_review_note, "No useful peak")
})

testthat::test_that("EIC review UI exposes combined mode and MS2 comparison without a candidate table", {
  snapshot <- create_project(new_test_parent(), "EIC UI", ion_modes = c("positive", "negative"))
  html <- htmltools::renderTags(eic_review_workspace_ui(function(id) paste0("eic-", id), snapshot))$html
  testthat::expect_match(html, "eic-compound_table", fixed = TRUE)
  testthat::expect_match(html, "eic-positive_eic", fixed = TRUE)
  testthat::expect_match(html, "eic-negative_eic", fixed = TRUE)
  testthat::expect_false(grepl("eic-candidate_table", html, fixed = TRUE))
  testthat::expect_false(grepl("eic-candidate_table", html, fixed = TRUE))
  testthat::expect_match(html, "eic-ms2_review_section", fixed = TRUE)
  testthat::expect_match(html, "Each metabolite is one row", fixed = TRUE)
})

testthat::test_that("EIC target summary can load a single compound", {
  fixture <- eic_review_test_fixture()
  one <- eic_review_target_summary(fixture$snapshot$root, "positive", compound_id = fixture$compound_id)
  testthat::expect_identical(one$compound_id, fixture$compound_id)
  none <- eic_review_target_summary(fixture$snapshot$root, "positive", compound_id = "CMP999999")
  testthat::expect_equal(nrow(none), 0L)
})

testthat::test_that("RMassBank annotation cache is reused without reopening raw files", {
  fixture <- eic_review_test_fixture()
  conn <- db_connect_project(fixture$snapshot$root, read_only = TRUE)
  spectrum_id <- DBI::dbGetQuery(conn, "SELECT source_spectrum_id FROM source_ms2_spectra")$source_spectrum_id[[1L]]
  DBI::dbDisconnect(conn)
  cached <- list(
    status = "completed",
    message = NULL,
    peaks = data.frame(mz = 80, intensity = 1000, formula = "C5H4O", formula_dppm = 1.2, stringsAsFactors = FALSE),
    summary = list(total_peaks = 1L, explained_peaks = 1L, peak_coverage = 100, intensity_coverage = 100, mode = "pH", adduct = "[M+H]+")
  )
  write_rmassbank_annotation_cache(fixture$snapshot$root, fixture$candidate_match_id, spectrum_id, cached)
  result <- annotate_source_ms2_rmassbank(fixture$snapshot$root, fixture$candidate_match_id, spectrum_id)
  testthat::expect_identical(result$status, "completed")
  testthat::expect_identical(result$peaks$formula, "C5H4O")
  testthat::expect_equal(result$peaks$mz, 80)
})

testthat::test_that("EIC traces can be built from scan peak lists without a second pass", {
  scan_peaks <- list(
    cbind(mz = c(100.0, 195.0877, 300.0), intensity = c(10, 50, 5)),
    cbind(mz = c(100.1, 195.0880, 400.0), intensity = c(8, 80, 6))
  )
  contexts <- data.frame(
    raw_file_id = "RAW1",
    sample_name = "MixA",
    ion_target_id = "IT1",
    adduct = "[M+H]+",
    theoretical_mz = 195.0877,
    reference_rt_min = 5.2,
    stringsAsFactors = FALSE
  )
  traces <- eic_traces_from_scan_peaks(scan_peaks, c(1.0, 2.0), contexts, "positive", ppm = 10)
  testthat::expect_equal(traces$intensity, c(50, 80))
  testthat::expect_equal(traces$rt_min, c(1.0, 2.0))
})

testthat::test_that("EIC scan indices downsample while keeping endpoints", {
  testthat::expect_equal(eic_downsample_scan_indices(10L, 20L), 1:10)
  idx <- eic_downsample_scan_indices(5000L, 1000L)
  testthat::expect_equal(length(idx), 1000L)
  testthat::expect_equal(idx[[1L]], 1L)
  testthat::expect_equal(idx[[length(idx)]], 5000L)
})

testthat::test_that("cache-only MS2 recommendations reuse disk cache and skip live annotation", {
  fixture <- eic_review_test_fixture()
  rows <- eic_review_compound_candidates(fixture$snapshot$root, fixture$compound_id)
  cold <- eic_review_candidate_recommendations(fixture$snapshot$root, rows, cache_only = TRUE)
  testthat::expect_true(all(is.na(cold$ms2_peak_coverage)))
  testthat::expect_false(any(cold$recommended))

  conn <- db_connect_project(fixture$snapshot$root, read_only = TRUE)
  spectrum_id <- DBI::dbGetQuery(conn, "SELECT source_spectrum_id FROM source_ms2_spectra")$source_spectrum_id[[1L]]
  DBI::dbDisconnect(conn)
  write_rmassbank_annotation_cache(
    fixture$snapshot$root, fixture$candidate_match_id, spectrum_id,
    list(
      status = "completed", message = NULL,
      peaks = data.frame(mz = 80, intensity = 1000, formula = "C5H4O", formula_dppm = 1.2, stringsAsFactors = FALSE),
      summary = list(total_peaks = 1L, explained_peaks = 1L, peak_coverage = 100, intensity_coverage = 100, mode = "pH", adduct = "[M+H]+")
    )
  )
  warmed <- eic_review_candidate_recommendations(fixture$snapshot$root, rows, cache_only = TRUE)
  testthat::expect_equal(warmed$ms2_peak_coverage, 100)
  testthat::expect_true(warmed$recommended[[1L]])
})

testthat::test_that("EIC traces are reused from disk cache without opening raw files", {
  fixture <- eic_review_test_fixture()
  contexts <- eic_review_compound_trace_context(fixture$snapshot$root, fixture$compound_id, "positive")
  traces <- data.frame(
    ion_mode = "positive",
    raw_file_id = contexts$raw_file_id[[1L]],
    sample_name = contexts$sample_name[[1L]],
    ion_target_id = contexts$ion_target_id[[1L]],
    adduct = contexts$adduct[[1L]],
    theoretical_mz = contexts$theoretical_mz[[1L]],
    reference_rt_min = contexts$reference_rt_min[[1L]],
    rt_min = 5.2,
    intensity = 42,
    trace_label = "cached",
    stringsAsFactors = FALSE
  )
  write_eic_trace_cache(fixture$snapshot$root, fixture$compound_id, "positive", contexts, 10, traces)
  result <- extract_compound_full_gradient_eic(fixture$snapshot$root, fixture$compound_id, "positive")
  testthat::expect_equal(result$intensity, 42)
  testthat::expect_identical(result$trace_label, "cached")
})

testthat::test_that("EIC session caches survive a same-project refresh", {
  eic_cache <- new.env(parent = emptyenv())
  ms2_cache <- new.env(parent = emptyenv())
  assign("keep", 1L, envir = eic_cache)
  assign("keep", 1L, envir = ms2_cache)
  testthat::expect_false(eic_review_reset_session_caches(eic_cache, ms2_cache, "/project-a", "/project-a"))
  testthat::expect_true(exists("keep", envir = eic_cache, inherits = FALSE))
  testthat::expect_true(eic_review_reset_session_caches(eic_cache, ms2_cache, "/project-a", "/project-b"))
  testthat::expect_false(exists("keep", envir = eic_cache, inherits = FALSE))
  testthat::expect_false(exists("keep", envir = ms2_cache, inherits = FALSE))
})

testthat::test_that("warming a completed raw file writes EIC and RMassBank disk caches", {
  fixture <- eic_review_test_fixture()
  conn <- db_connect_project(fixture$snapshot$root, read_only = TRUE)
  raw_file_id <- DBI::dbGetQuery(conn, "SELECT raw_file_id FROM raw_files")$raw_file_id[[1L]]
  spectrum_id <- DBI::dbGetQuery(conn, "SELECT source_spectrum_id FROM source_ms2_spectra")$source_spectrum_id[[1L]]
  DBI::dbDisconnect(conn)
  contexts <- eic_review_compound_trace_context(fixture$snapshot$root, fixture$compound_id, "positive")
  traces <- data.frame(
    ion_mode = "positive",
    raw_file_id = contexts$raw_file_id[[1L]],
    sample_name = contexts$sample_name[[1L]],
    ion_target_id = contexts$ion_target_id[[1L]],
    adduct = contexts$adduct[[1L]],
    theoretical_mz = contexts$theoretical_mz[[1L]],
    reference_rt_min = contexts$reference_rt_min[[1L]],
    rt_min = 5.2,
    intensity = 42,
    trace_label = "warmed",
    stringsAsFactors = FALSE
  )
  annotation <- list(
    status = "completed",
    message = NULL,
    peaks = data.frame(mz = 80, intensity = 1000, formula = "C5H4O", stringsAsFactors = FALSE),
    summary = list(total_peaks = 1L, explained_peaks = 1L, peak_coverage = 100, intensity_coverage = 100, mode = "pH", adduct = "[M+H]+")
  )
  warmed <- warm_raw_file_review_caches(
    fixture$snapshot$root, raw_file_id,
    extract_file = function(...) traces,
    annotate = function(...) annotation
  )
  testthat::expect_identical(warmed$compounds, 1L)
  testthat::expect_identical(warmed$annotations, 1L)
  result <- extract_compound_full_gradient_eic(fixture$snapshot$root, fixture$compound_id, "positive")
  testthat::expect_equal(result$intensity, 42)
  testthat::expect_identical(result$trace_label, "warmed")
  annotated <- annotate_source_ms2_rmassbank(fixture$snapshot$root, fixture$candidate_match_id, spectrum_id)
  testthat::expect_identical(annotated$status, "completed")
  testthat::expect_identical(annotated$peaks$formula, "C5H4O")
})

testthat::test_that("EIC review server renders one combined metabolite table", {
  snapshot <- create_project(new_test_parent(), "EIC server", ion_modes = c("positive", "negative"))
  shiny::testServer(
    mod_eic_review_server,
    args = list(current_project = shiny::reactive(snapshot), refresh_project = function() NULL),
    {
      session$flushReact()
      testthat::expect_match(paste(as.character(output$compound_table), collapse = ""), "This project has no", fixed = TRUE)
    }
  )
})

testthat::test_that("EIC metabolite table can keep only pending compounds", {
  compounds <- data.frame(
    compound_id = c("CMP000001", "CMP000002", "CMP000003", "CMP000004"),
    preferred_name = c("Pending", "Accepted", "Partial", "No peak"),
    review_status = c("needs_review", "accepted", "partially_accepted", "no_candidate"),
    stringsAsFactors = FALSE
  )
  pending <- eic_filter_compounds(compounds, "pending")
  testthat::expect_identical(pending$compound_id, c("CMP000001", "CMP000003"))
  testthat::expect_identical(nrow(eic_filter_compounds(compounds, "all")), 4L)
  reviewed <- eic_filter_compounds(compounds, "reviewed")
  testthat::expect_identical(reviewed$compound_id, c("CMP000002", "CMP000004"))
})

testthat::test_that("EIC metabolite table restore keeps search and column filters", {
  compounds <- data.frame(compound_id = sprintf("CMP%06d", 1:30), stringsAsFactors = FALSE)
  restored <- eic_restore_table_state(
    compounds, saved_start = 12L, saved_id = "CMP000015", page_length = 12L,
    saved_search = "carnitine",
    saved_columns = list(list(search = "In review"), NULL, list(search = "CMP"))
  )
  testthat::expect_identical(restored$start, 12L)
  testthat::expect_identical(restored$selected, 15L)
  testthat::expect_identical(restored$search, "carnitine")
  testthat::expect_identical(restored$columns[[1]]$search, "In review")
  testthat::expect_identical(restored$columns[[3]]$search, "CMP")
})

testthat::test_that("EIC workspace UI has a pending-status filter", {
  snapshot <- create_project(new_test_parent(), "EIC pending filter", ion_modes = c("positive", "negative"))
  html <- htmltools::renderTags(eic_review_workspace_ui(function(id) paste0("eic-", id), snapshot))$html
  testthat::expect_match(html, "eic-compound_status_filter", fixed = TRUE)
  testthat::expect_match(html, "Pending", fixed = TRUE)
})

testthat::test_that("primary adducts are hardcoded to [M+H]+ and [M-H]-", {
  testthat::expect_identical(eic_primary_adducts(), c("[M+H]+", "[M-H]-"))
  testthat::expect_true(eic_is_primary_adduct("[M+H]+"))
  testthat::expect_true(eic_is_primary_adduct("[M-H]-"))
  testthat::expect_false(eic_is_primary_adduct("[M+Na]+"))
  testthat::expect_false(eic_is_primary_adduct("[M+NH4]+"))
  testthat::expect_identical(eic_primary_adduct_for_mode("positive"), "[M+H]+")
  testthat::expect_identical(eic_primary_adduct_for_mode("negative"), "[M-H]-")
  testthat::expect_equal(eic_trace_line_width("[M+H]+"), 3.2)
  testthat::expect_equal(eic_trace_line_width("[M-H]-"), 3.2)
  testthat::expect_equal(eic_trace_line_width("[M+Na]+"), 1.6)
})

testthat::test_that("EIC and MS2 cards default to primary adducts and keep original labels", {
  rows <- data.frame(
    candidate_match_id = c("C1", "C2", "C3"),
    ion_mode = c("positive", "positive", "negative"),
    adduct = c("[M+NH4]+", "[M+H]+", "[M-H]-"),
    candidate_label = c("P01", "P02", "N01"),
    apex_rt_min = c(1.0, 2.0, 1.5),
    stringsAsFactors = FALSE
  )
  hidden <- eic_visible_adduct_rows(rows, show_other = FALSE)
  testthat::expect_identical(hidden$adduct, c("[M+H]+", "[M-H]-"))
  testthat::expect_identical(hidden$candidate_label, c("P02", "N01"))
  shown <- eic_visible_adduct_rows(rows, show_other = TRUE)
  testthat::expect_identical(shown$candidate_label, c("P02", "N01", "P01"))
  testthat::expect_identical(shown$adduct, c("[M+H]+", "[M-H]-", "[M+NH4]+"))
})

testthat::test_that("missing primary adducts show an empty state instead of substituting another adduct", {
  testthat::expect_match(
    eic_full_gradient_empty_message("positive", missing_primary = TRUE),
    "[M+H]+",
    fixed = TRUE
  )
  testthat::expect_match(
    eic_full_gradient_empty_message("negative", missing_primary = TRUE),
    "Show other adducts",
    fixed = TRUE
  )
  fixture <- eic_review_test_fixture(c("[M+H]+", "[M+NH4]+"), "[M+NH4]+")
  contexts <- eic_review_compound_trace_context(fixture$snapshot$root, fixture$compound_id, "positive")
  testthat::expect_setequal(contexts$adduct, c("[M+H]+", "[M+NH4]+"))
  primary <- eic_filter_trace_contexts(contexts, eic_primary_adducts())
  testthat::expect_identical(unique(primary$adduct), "[M+H]+")
  other <- eic_filter_trace_contexts(contexts, setdiff(unique(contexts$adduct), eic_primary_adducts()))
  testthat::expect_identical(unique(other$adduct), "[M+NH4]+")
  candidates <- eic_review_compound_candidates(fixture$snapshot$root, fixture$compound_id)
  testthat::expect_equal(nrow(eic_visible_adduct_rows(candidates, show_other = FALSE)), 0L)
  testthat::expect_equal(nrow(eic_visible_adduct_rows(candidates, show_other = TRUE)), 1L)
  workspace <- eic_review_workspace(fixture$snapshot$root, "positive")
  testthat::expect_identical(workspace$compounds$candidate_count, 1L)
  testthat::expect_identical(workspace$compounds$ion_target_count, 2L)
})

testthat::test_that("EIC workspace UI shares a switch for other adducts", {
  snapshot <- create_project(new_test_parent(), "EIC adduct switch", ion_modes = c("positive", "negative"))
  html <- htmltools::renderTags(eic_review_workspace_ui(function(id) paste0("eic-", id), snapshot))$html
  testthat::expect_match(html, "Show other adducts", fixed = TRUE)
  testthat::expect_match(html, "eic-show_other_adducts", fixed = TRUE)
})


testthat::test_that("EIC full-gradient plots skip re-render when only review state changed", {
  fixture <- eic_review_test_fixture()
  root <- fixture$snapshot$root
  snapshot <- open_project(root)
  shiny::testServer(
    mod_eic_review_server,
    args = list(current_project = shiny::reactive(snapshot), refresh_project = function() NULL),
    {
      session$flushReact()
      selected_compound_id(fixture$compound_id)
      session$flushReact()

      plot_cache_key <- paste(root, fixture$compound_id, "positive", "full-gradient", sep = "::")
      assign(
        plot_cache_key,
        structure(data.frame(), extraction_error = "SENTINEL_PLOT"),
        envir = eic_cache
      )

      session$setInputs(confirm_finish_compound_review = 1)
      session$flushReact()

      decided <- eic_review_candidates(root, fixture$ion_target_id)
      testthat::expect_identical(decided$decision, "rejected")
      testthat::expect_identical(decided$rejection_reason, "not_selected")

      testthat::expect_identical(
        attr(get(plot_cache_key, envir = eic_cache, inherits = FALSE), "extraction_error") %||% "",
        "SENTINEL_PLOT"
      )

      rendered <- paste(as.character(output$positive_eic), collapse = " ")
      testthat::expect_false(grepl("SENTINEL_PLOT", rendered, fixed = TRUE))
    }
  )
})

testthat::test_that("EIC plots re-render when the selected compound changes", {
  fixture <- eic_review_test_fixture()
  root <- fixture$snapshot$root
  snapshot <- open_project(root)
  shiny::testServer(
    mod_eic_review_server,
    args = list(current_project = shiny::reactive(snapshot), refresh_project = function() NULL),
    {
      session$flushReact()
      selected_compound_id(fixture$compound_id)
      session$flushReact()

      plot_cache_key <- paste(root, fixture$compound_id, "positive", "full-gradient", sep = "::")
      assign(
        plot_cache_key,
        structure(data.frame(), extraction_error = "SENTINEL_RESELECT"),
        envir = eic_cache
      )

      selected_compound_id(NULL)
      session$flushReact()
      selected_compound_id(fixture$compound_id)
      session$flushReact()

      rendered <- paste(as.character(output$positive_eic), collapse = " ")
      testthat::expect_true(grepl("SENTINEL_RESELECT", rendered, fixed = TRUE))
    }
  )
})

testthat::test_that("EIC review memoizes MS2 spectra reads per candidate", {
  fixture <- eic_review_test_fixture()
  snapshot <- open_project(fixture$snapshot$root)
  shiny::testServer(
    mod_eic_review_server,
    args = list(current_project = shiny::reactive(snapshot), refresh_project = function() NULL),
    {
      session$flushReact()
      selected_compound_id(fixture$compound_id)
      session$flushReact()

      spectra_key <- paste(snapshot$root, fixture$candidate_match_id, sep = "::")
      if (exists(spectra_key, envir = ms2_cache, inherits = FALSE)) {
        rm(list = spectra_key, envir = ms2_cache)
      }
      counter <- new.env(parent = emptyenv())
      counter$n <- 0L
      original <- eic_review_ms2_spectra
      assign(
        "eic_review_ms2_spectra",
        function(project_root, candidate_match_id) {
          counter$n <- counter$n + 1L
          original(project_root, candidate_match_id)
        },
        envir = environment(cached_ms2_spectra)
      )
      on.exit(rm("eic_review_ms2_spectra", envir = environment(cached_ms2_spectra)), add = TRUE)
      first <- cached_ms2_spectra(fixture$candidate_match_id)
      second <- cached_ms2_spectra(fixture$candidate_match_id)
      testthat::expect_equal(counter$n, 1L)
      testthat::expect_equal(nrow(first), nrow(second))
      testthat::expect_gt(nrow(first), 0L)
    }
  )
})

testthat::test_that("EIC rejection reasons include EIC peak shape and MS2 quality codes", {
  reasons <- eic_review_rejection_reasons()
  testthat::expect_identical(unname(reasons["Poor EIC peak shape"]), "poor_peak_shape")
  testthat::expect_true(all(c(
    "ms2_signal_too_low", "ms2_precursor_only", "ms2_explainability_poor"
  ) %in% unname(reasons)))
  testthat::expect_identical(unname(reasons["MS2 signal too low"]), "ms2_signal_too_low")
  testthat::expect_identical(unname(reasons["MS2 has too few peaks (precursor only)"]), "ms2_precursor_only")
  testthat::expect_identical(unname(reasons["MS2 peak explainability too poor"]), "ms2_explainability_poor")
})

testthat::test_that("new MS2 rejection reasons persist on a candidate", {
  fixture <- eic_review_test_fixture()
  save_eic_candidate_reviews(
    fixture$snapshot$root, fixture$candidate_match_id, "rejected",
    rejection_reason = "ms2_signal_too_low", actor = "test"
  )
  rejected <- eic_review_candidates(fixture$snapshot$root, fixture$ion_target_id)
  testthat::expect_identical(rejected$decision, "rejected")
  testthat::expect_identical(rejected$rejection_reason, "ms2_signal_too_low")
})

testthat::test_that("finish review selects the next pending compound and clears when none remain", {
  compounds <- data.frame(
    compound_id = c("CMP000001", "CMP000002", "CMP000003"),
    review_status = c("needs_review", "needs_review", "accepted"),
    stringsAsFactors = FALSE
  )
  pending <- eic_filter_compounds(compounds, "pending")
  testthat::expect_identical(eic_next_visible_compound_id(pending, "CMP000001"), "CMP000002")
  testthat::expect_true(is.null(eic_next_visible_compound_id(pending, "CMP000002")))
  after <- pending[pending$compound_id != "CMP000001", , drop = FALSE]
  testthat::expect_identical(
    eic_next_compound_after_finish(pending, after, "CMP000001"),
    "CMP000002"
  )
  testthat::expect_true(is.null(eic_next_compound_after_finish(pending, after[0, , drop = FALSE], "CMP000002")))
})

testthat::test_that("stale MS2 output ids are the ones no longer in the current candidate set", {
  testthat::expect_identical(
    eic_stale_output_ids(c("C1", "C2", "C3"), c("C3", "C4")),
    c("C1", "C2")
  )
  testthat::expect_identical(eic_stale_output_ids(character(), "C1"), character())
})
