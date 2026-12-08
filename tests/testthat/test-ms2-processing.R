add_rt_is_compound <- function(project_root, name, formula, mass, reference_rt, observed_rt) {
  compound_id <- commit_standard_record(project_root, name)$compound_id
  conn <- db_connect_project(project_root)
  DBI::dbExecute(
    conn, "UPDATE compounds SET molecular_formula = ?, monoisotopic_mass = ?, updated_at = ? WHERE compound_id = ?",
    params = list(formula, mass, utc_now(), compound_id)
  )
  DBI::dbDisconnect(conn)
  save_ion_targets(project_root, "positive", compound_id, "[M+H]+", stats::setNames(reference_rt, compound_id))
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  raw <- DBI::dbGetQuery(conn, "SELECT id, raw_file_id FROM raw_files WHERE deleted_at IS NULL LIMIT 1")
  mapped <- DBI::dbGetQuery(
    conn,
    "SELECT c.compound_id FROM raw_file_compound_mappings m JOIN compounds c ON c.id = m.compound_fk WHERE m.raw_file_fk = ? AND m.deleted_at IS NULL",
    params = list(raw$id[[1L]])
  )$compound_id
  DBI::dbDisconnect(conn)
  on.exit(NULL, add = FALSE)
  save_raw_file_mapping(project_root, raw$raw_file_id[[1L]], unique(c(mapped, compound_id)))
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  raw_fk <- raw$id[[1L]]
  run_fk <- DBI::dbGetQuery(conn, "SELECT id FROM raw_processing_runs WHERE is_current = 1 LIMIT 1")$id[[1L]]
  mapping_fk <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT m.id FROM raw_file_compound_mappings m JOIN compounds c ON c.id = m.compound_fk",
      "WHERE m.raw_file_fk = ? AND c.compound_id = ? AND m.deleted_at IS NULL"
    ),
    params = list(raw_fk, compound_id)
  )$id[[1L]]
  target <- DBI::dbGetQuery(
    conn,
    "SELECT id, theoretical_mz FROM ion_targets WHERE compound_fk = (SELECT id FROM compounds WHERE compound_id = ?)",
    params = list(compound_id)
  )
  next_index <- DBI::dbGetQuery(conn, "SELECT COALESCE(MAX(xcms_peak_index), 0) + 1 AS n FROM detected_chrom_peaks WHERE processing_run_fk = ?", params = list(run_fk))$n[[1L]]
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
  peak_fk <- DBI::dbGetQuery(conn, "SELECT id FROM detected_chrom_peaks WHERE detected_peak_id = ?", params = list(peak_id))$id[[1L]]
  candidate_id <- next_public_id(conn, "PEAK_CANDIDATE")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO ion_peak_candidate_matches(candidate_match_id, processing_run_fk, mapping_fk, detected_peak_fk, ion_target_fk, reference_rt_min,",
      "mass_error_ppm, rt_error_min, match_strategy, candidate_rank, match_score, created_at)",
      "VALUES (?, ?, ?, ?, ?, ?, 0, ?, 'mz_and_rt', 1, 1, ?)"
    ),
    params = list(candidate_id, run_fk, mapping_fk, peak_fk, target$id[[1L]], reference_rt, observed_rt - reference_rt, now)
  )
  DBI::dbDisconnect(conn)
  on.exit(NULL, add = FALSE)
  save_eic_candidate_reviews(project_root, candidate_id, "accepted", actor = "test")
  compound_id
}

ms2_processing_test_fixture <- function(with_rt = TRUE) {
  snapshot <- create_project(new_test_parent(), "MS2 processing", ion_modes = "positive")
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
  compound_id <- commit_standard_record(snapshot$root, "Aspirin")$compound_id
  conn <- db_connect_project(snapshot$root)
  DBI::dbExecute(conn, "UPDATE compounds SET molecular_formula = 'C9H8O4', monoisotopic_mass = 180.042259, updated_at = ? WHERE compound_id = ?", params = list(utc_now(), compound_id))
  DBI::dbDisconnect(conn)
  save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+", stats::setNames(5, compound_id))

  raw_source <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", raw_source)
  batch_id <- create_raw_file_import_batch(snapshot$root, "MS2-QC batch")
  imported <- import_raw_file(
    snapshot$root, raw_source, "positive",
    import_batch_id = batch_id, sample_name = "MS2-QC"
  )
  save_raw_file_mapping(snapshot$root, imported$raw_file_id, compound_id)
  processing_run_id <- create_raw_processing_run(snapshot$root, imported$raw_file_id)

  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  raw_fk <- DBI::dbGetQuery(conn, "SELECT id FROM raw_files WHERE raw_file_id = ?", params = list(imported$raw_file_id))$id[[1L]]
  run_fk <- DBI::dbGetQuery(conn, "SELECT id FROM raw_processing_runs WHERE processing_run_id = ?", params = list(processing_run_id))$id[[1L]]
  mapping_fk <- DBI::dbGetQuery(conn, "SELECT id FROM raw_file_compound_mappings WHERE raw_file_fk = ? AND deleted_at IS NULL", params = list(raw_fk))$id[[1L]]
  target <- DBI::dbGetQuery(conn, "SELECT id, ion_target_id, theoretical_mz FROM ion_targets WHERE compound_fk = (SELECT id FROM compounds WHERE compound_id = ?)", params = list(compound_id))

  peak_id <- next_public_id(conn, "DETECTED_PEAK")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO detected_chrom_peaks(detected_peak_id, processing_run_fk, raw_file_fk, xcms_peak_index, mz, mz_min, mz_max,",
      "apex_rt_min, rt_min, rt_max, peak_area, baseline_corrected_area, apex_intensity, signal_to_noise, peak_width_sec, gaussian_fit, quality_score, quality_status, created_at)",
      "VALUES (?, ?, ?, 1, ?, ?, ?, 5, 4.95, 5.05, 100000, 90000, 30000, 20, 6, 0.95, 0.95, 'qualified', ?)"
    ),
    params = list(peak_id, run_fk, raw_fk, target$theoretical_mz[[1L]], target$theoretical_mz[[1L]] - 0.001, target$theoretical_mz[[1L]] + 0.001, now)
  )
  peak_fk <- DBI::dbGetQuery(conn, "SELECT id FROM detected_chrom_peaks WHERE detected_peak_id = ?", params = list(peak_id))$id[[1L]]
  candidate_id <- next_public_id(conn, "PEAK_CANDIDATE")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO ion_peak_candidate_matches(candidate_match_id, processing_run_fk, mapping_fk, detected_peak_fk, ion_target_fk, reference_rt_min,",
      "mass_error_ppm, rt_error_min, match_strategy, candidate_rank, match_score, created_at)",
      "VALUES (?, ?, ?, ?, ?, 5, 0, 0, 'mz_and_rt', 1, 1, ?)"
    ),
    params = list(candidate_id, run_fk, mapping_fk, peak_fk, target$id[[1L]], now)
  )
  candidate_fk <- DBI::dbGetQuery(conn, "SELECT id FROM ion_peak_candidate_matches WHERE candidate_match_id = ?", params = list(candidate_id))$id[[1L]]
  source_ids <- character(2)
  for (i in 1:2) {
    source_ids[[i]] <- next_public_id(conn, "SOURCE_MS2")
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO source_ms2_spectra(source_spectrum_id, processing_run_fk, raw_file_fk, scan_index, precursor_mz, precursor_charge,",
        "precursor_intensity, retention_time_min, collision_energy, total_ion_current, base_peak_intensity, created_at)",
        "VALUES (?, ?, ?, ?, ?, 1, 10000, ?, 25, 20000, 10000, ?)"
      ),
      params = list(source_ids[[i]], run_fk, raw_fk, i, target$theoretical_mz[[1L]], 5 + i * 0.001, now)
    )
    source_fk <- DBI::dbGetQuery(conn, "SELECT id FROM source_ms2_spectra WHERE source_spectrum_id = ?", params = list(source_ids[[i]]))$id[[1L]]
    DBI::dbExecute(
      conn,
      "INSERT INTO peak_ms2_associations(candidate_match_fk, source_ms2_fk, precursor_error_ppm, rt_distance_min, association_score, is_primary, created_at) VALUES (?, ?, 0, 0.001, 1, ?, ?)",
      params = list(candidate_fk, source_fk, as.integer(i == 1L), now)
    )
  }
  DBI::dbExecute(conn, "UPDATE raw_processing_runs SET status = 'completed', detected_peak_count = 1, qualified_peak_count = 1, candidate_match_count = 1, completed_at = ?, updated_at = ? WHERE id = ?", params = list(now, now, run_fk))
  DBI::dbDisconnect(conn)
  on.exit(NULL, add = FALSE)
  save_eic_candidate_reviews(snapshot$root, candidate_id, "accepted", actor = "test")
  if (isTRUE(with_rt)) {
    is_id <- add_rt_is_compound(snapshot$root, "IS-A", "C8H10N4O2", 194.080376, 2.0, 2.2)
    save_rt_internal_standards(snapshot$root, "positive", is_id, actor = "test")
    save_rt_reference_rts(snapshot$root, "positive", stats::setNames(2.0, is_id), actor = "test")
    run_rt_processing(snapshot$root, batch_id, "positive", calibration_model = "shift", actor = "test")
  }
  list(
    snapshot = snapshot,
    candidate_match_id = candidate_id,
    source_ids = source_ids,
    import_batch_id = batch_id
  )
}

testthat::test_that("migrations 012 and 013 create processing and formal library storage", {
  snapshot <- create_project(new_test_parent(), "MS2 schema", ion_modes = "positive")
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  testthat::expect_true(all(c("ms2_electronic_noise_rules", "ms2_processing_runs", "processed_ms2_spectra", "processed_ms2_peaks") %in% DBI::dbListTables(conn)))
  columns <- DBI::dbGetQuery(conn, "PRAGMA table_info(processed_ms2_spectra)")$name
  testthat::expect_true(all(c("mass_correction_ppm", "retained_tic_proportion", "mean_similarity") %in% columns))
  testthat::expect_true(all(c("library_entries", "library_spectra", "library_spectrum_peaks") %in% DBI::dbListTables(conn)))
  run_columns <- DBI::dbGetQuery(conn, "PRAGMA table_info(ms2_processing_runs)")$name
  testthat::expect_true(all(c("review_status", "review_note", "reviewed_at") %in% run_columns))
})

testthat::test_that("dynamic noise filtering keeps protected peaks and records reasons", {
  peaks <- data.frame(mz = c(50, 60, 70, 80), intensity = c(5, 10, 1000, 5000))
  rules <- data.frame(id = 1L, noise_mz = 60, tolerance_da = 0.01)
  filtered <- dynamic_noise_filter(peaks, list(protected_top_peaks = 2, minimum_retained_peaks = 2, warning_retained_peaks = 2), rules)
  testthat::expect_identical(filtered$peaks$removal_reason[[2L]], "electronic_noise")
  testthat::expect_true(all(filtered$peaks$kept[3:4] == 1L))
  testthat::expect_equal(filtered$summary$retained_peak_count, 2L)
  testthat::expect_identical(filtered$summary$qc_status, "pass")
})

testthat::test_that("recommended electronic-noise peaks are opt-in by name and mz only", {
  catalog <- ms2_recommended_electronic_noise_peaks()
  testthat::expect_equal(nrow(catalog), 7L)
  testthat::expect_identical(sort(names(catalog)), c("name", "noise_mz"))
  testthat::expect_equal(
    catalog$noise_mz,
    c(98.9753, 116.9858, 134.9964, 90.9477, 89.9399, 132.9582, 108.9582)
  )
  testthat::expect_true(all(c(
    "Protonated sulfuric acid, H3SO4⁺",
    "H3SO4⁺·H2O (sulfuric acid monohydrate cluster)",
    "H3SO4⁺·2H2O (sulfuric acid dihydrate cluster)",
    "Phosphate-related background cluster",
    "Phosphate-related background cluster (ΔH from 90.9477)",
    "Chloride-related background cluster"
  ) %in% catalog$name))
  testthat::expect_equal(sum(catalog$name == "Chloride-related background cluster"), 2L)

  snapshot <- create_project(new_test_parent(), "MS2 recommended noise", ion_modes = c("positive", "negative"))
  testthat::expect_equal(nrow(ms2_noise_rules(snapshot$root, "positive", enabled_only = TRUE)), 0L)

  sync_ms2_recommended_noise_rules(snapshot$root, "positive", selected_mz = 98.9753, actor = "test")
  enabled <- ms2_noise_rules(snapshot$root, "positive", enabled_only = TRUE)
  testthat::expect_equal(nrow(enabled), 1L)
  testthat::expect_equal(enabled$noise_mz[[1L]], 98.9753)
  testthat::expect_identical(enabled$rule_name[[1L]], "Protonated sulfuric acid, H3SO4⁺")
  testthat::expect_equal(nrow(ms2_noise_rules(snapshot$root, "negative", enabled_only = TRUE)), 0L)

  filtered <- dynamic_noise_filter(
    data.frame(mz = c(98.9753, 80), intensity = c(5000, 4000)),
    list(protected_top_peaks = 2, minimum_retained_peaks = 1, warning_retained_peaks = 1),
    enabled
  )
  testthat::expect_identical(filtered$peaks$removal_reason[[1L]], "electronic_noise")
  testthat::expect_equal(filtered$peaks$kept[[2L]], 1L)

  save_ms2_noise_rule(snapshot$root, "positive", "custom solvent", 200.1, 0.005, "hand-filled", actor = "test")
  sync_ms2_recommended_noise_rules(snapshot$root, "positive", selected_mz = numeric(), actor = "test")
  rules <- ms2_noise_rules(snapshot$root, "positive")
  recommended <- rules[abs(rules$noise_mz - 98.9753) < 1e-9, , drop = FALSE]
  custom <- rules[abs(rules$noise_mz - 200.1) < 1e-9, , drop = FALSE]
  testthat::expect_equal(recommended$enabled[[1L]], 0L)
  testthat::expect_equal(custom$enabled[[1L]], 1L)

  html <- htmltools::renderTags(ms2_processing_workspace_ui(function(id) paste0("ms2-", id), snapshot))$html
  testthat::expect_match(html, "recommended_noise_peaks", fixed = TRUE)
  testthat::expect_match(html, "ms2-recommended-noise-table", fixed = TRUE)
  for (mz in catalog$noise_mz) testthat::expect_match(html, as.character(mz), fixed = TRUE)
  testthat::expect_match(html, "Protonated sulfuric acid", fixed = TRUE)
  testthat::expect_false(grepl("63 谱", html, fixed = TRUE))
  testthat::expect_false(grepl("将剔除", html, fixed = TRUE))
  recommended_block <- sub(".*class=\"ms2-recommended-noise\"", "class=\"ms2-recommended-noise\"", html)
  recommended_block <- sub("ms2-noise-form.*", "", recommended_block)
  testthat::expect_false(grepl("checked", recommended_block, ignore.case = TRUE))
  testthat::expect_gte(length(gregexpr("<tr", recommended_block, ignore.case = TRUE)[[1L]]), 4L)
})

testthat::test_that("fragment correction, cosine and one-peak consensus handle boundaries", {
  filtered <- dynamic_noise_filter(data.frame(
    mz = c(50, 60), intensity = c(100, 200), formula = c("C2H2", "C3H8"), formula_dppm = c(2, 4)
  ), list(protected_top_peaks = 2, minimum_retained_peaks = 1, warning_retained_peaks = 1))
  corrected <- apply_fragment_mass_correction(filtered)
  testthat::expect_true(is.finite(corrected$summary$mass_correction_ppm))
  testthat::expect_false(isTRUE(all.equal(corrected$peaks$raw_mz, corrected$peaks$processed_mz)))
  testthat::expect_equal(ms2_cosine_similarity(corrected$peaks, corrected$peaks), 1)

  single <- list(list(peaks = corrected$peaks[1, , drop = FALSE], summary = list(qc_status = "pass")))
  consensus <- build_ms2_consensus(single)
  testthat::expect_equal(nrow(consensus), 1L)
  testthat::expect_equal(consensus$support_fraction, 1)
})

testthat::test_that("processing run persists cleaned members and consensus output", {
  fixture <- ms2_processing_test_fixture()
  spectra_reader <- function(project_root, candidate_match_id) data.frame(
    source_spectrum_id = fixture$source_ids, precursor_mz = c(181.0495, 181.0495),
    collision_energy = c(25, 25), retention_time_min = c(5.001, 5.002), stringsAsFactors = FALSE
  )
  annotation_reader <- function(project_root, candidate_match_id, source_spectrum_id) {
    shift <- if (source_spectrum_id == fixture$source_ids[[1L]]) 0 else 0.001
    list(peaks = data.frame(
      mz = c(50, 60, 70, 80) + shift, intensity = c(10, 20, 1000, 5000),
      formula = c("", "", "C3H2O2", "C5H4O"), formula_dppm = c(NA, NA, 1, 2)
    ))
  }
  run_id <- create_ms2_processing_run(
    fixture$snapshot$root, fixture$candidate_match_id,
    list(protected_top_peaks = 2, minimum_retained_peaks = 2, warning_retained_peaks = 2, similarity_threshold = 0.7), actor = "test"
  )
  run <- run_ms2_processing(
    fixture$snapshot$root, run_id, actor = "test",
    spectra_reader = spectra_reader, annotation_reader = annotation_reader,
    peak_reader = function(...) stop("peak reader should not be called")
  )
  testthat::expect_identical(run$output_type, "consensus")
  result <- ms2_processing_result(fixture$snapshot$root, run_id)
  testthat::expect_equal(sum(result$spectra$spectrum_type == "consensus"), 1L)
  testthat::expect_equal(sum(result$spectra$is_selected), 1L)
  testthat::expect_true(all(c("raw_mz", "processed_mz", "removal_reason", "fragment_formula") %in% names(result$peaks)))

  missing_compound <- commit_standard_record(fixture$snapshot$root, "No spectrum compound")$compound_id
  testthat::expect_error(commit_library_entry(fixture$snapshot$root, run_id, actor = "test"), "finished and approved")
  review_ms2_processing_run(fixture$snapshot$root, run_id, "approved", "qualified spectrum", "test")
  committed <- library_entries(fixture$snapshot$root)
  testthat::expect_equal(nrow(committed), 1L)
  repeated <- commit_library_entry(fixture$snapshot$root, run_id, "formal test entry", "test")
  testthat::expect_identical(repeated$library_entry_id, committed$library_entry_id[[1L]])
  testthat::expect_equal(nrow(library_entries(fixture$snapshot$root)), 1L)
  coverage <- library_compound_coverage(fixture$snapshot$root)
  testthat::expect_equal(nrow(coverage), 3L)
  testthat::expect_identical(coverage$coverage_status[coverage$compound_id == missing_compound], "no_ion_target")
  testthat::expect_equal(sum(coverage$coverage_status == "in_library"), 1L)
  testthat::expect_equal(sum(coverage$library_spectrum_count), 1L)
  summary <- library_summary(fixture$snapshot$root)
  testthat::expect_equal(summary$entries, 1L)
  testthat::expect_equal(summary$spectra, 1L)
  testthat::expect_equal(summary$compounds_in_library, 1L)

  bundle <- tempfile(fileext = ".zip")
  export_library_bundle(fixture$snapshot$root, bundle)
  exported <- utils::unzip(bundle, list = TRUE)$Name
  testthat::expect_identical(sort(exported), sort(c(
    "compound_coverage.csv", "library_entries.csv", "library.msp", "library.mgf"
  )))
  extract_dir <- tempfile("library-export-check-")
  dir.create(extract_dir)
  utils::unzip(bundle, exdir = extract_dir)
  coverage_csv <- utils::read.csv(file.path(extract_dir, "compound_coverage.csv"), stringsAsFactors = FALSE)
  entries_csv <- utils::read.csv(file.path(extract_dir, "library_entries.csv"), stringsAsFactors = FALSE)
  testthat::expect_true("uploaded_name" %in% names(coverage_csv))
  testthat::expect_true("uploaded_name" %in% names(entries_csv))
  mgf_text <- paste(readLines(file.path(extract_dir, "library.mgf"), warn = FALSE), collapse = "\n")
  testthat::expect_match(mgf_text, "DB#=", fixed = TRUE)
  testthat::expect_match(mgf_text, "FORMULA=", fixed = TRUE)
  testthat::expect_match(mgf_text, "PRECURSOR_TYPE=", fixed = TRUE)
  testthat::expect_match(mgf_text, "IONMODE=", fixed = TRUE)
  testthat::expect_match(mgf_text, "COLLISION_ENERGY=", fixed = TRUE)
  testthat::expect_match(mgf_text, "SPECTRUM_TYPE=", fixed = TRUE)
})

testthat::test_that("MS2 Processing UI puts parameters before units and exposes batch processing", {
  snapshot <- create_project(new_test_parent(), "MS2 UI", ion_modes = c("positive", "negative"))
  html <- htmltools::renderTags(ms2_processing_workspace_ui(function(id) paste0("ms2-", id), snapshot))$html
  testthat::expect_match(html, "ms2-unit_table", fixed = TRUE)
  testthat::expect_match(html, "ms2-run_pending_processing", fixed = TRUE)
  testthat::expect_match(html, "ms2-approve_all_processing", fixed = TRUE)
  testthat::expect_match(html, "ms2-noise_rules", fixed = TRUE)
  testthat::expect_lt(regexpr("ms2-approve_all_processing", html, fixed = TRUE)[[1L]], regexpr("Processing Units", html, fixed = TRUE)[[1L]])
  testthat::expect_match(html, "ms2-result_ui", fixed = TRUE)
  testthat::expect_lt(regexpr("Processing Parameters", html, fixed = TRUE)[[1L]], regexpr("Processing Units", html, fixed = TRUE)[[1L]])
  testthat::expect_lt(regexpr("Electronic Noise Rules", html, fixed = TRUE)[[1L]], regexpr("Processing Units", html, fixed = TRUE)[[1L]])
  testthat::expect_match(html, "2. Processing Units", fixed = TRUE)
  testthat::expect_match(html, "3. Processing Result", fixed = TRUE)
  testthat::expect_false(grepl("2. Remove electronic-noise peaks", html, fixed = TRUE))
  testthat::expect_match(html, "ms2-parameter-steps-grid", fixed = TRUE)
  testthat::expect_match(html, "ms2-parameter-help", fixed = TRUE)
  testthat::expect_match(html, "master switch", fixed = TRUE)
  testthat::expect_match(html, "highest-intensity peaks are not removed as dynamic noise during DNF", fixed = TRUE)
  testthat::expect_false(grepl("in the table below first", html, fixed = TRUE))
  testthat::expect_false(grepl("selected_context", html, fixed = TRUE))
  testthat::expect_match(html, "Filter dynamic-noise peaks", fixed = TRUE)
  testthat::expect_match(html, "Use explained fragments for mass correction", fixed = TRUE)
  testthat::expect_match(html, "Compute consensus spectrum", fixed = TRUE)
  testthat::expect_lt(regexpr("Electronic Noise Rules", html, fixed = TRUE)[[1L]], regexpr("electronic_noise_enabled", html, fixed = TRUE)[[1L]])
  testthat::expect_lt(regexpr("Filter dynamic-noise peaks", html, fixed = TRUE)[[1L]], regexpr("dnf_threshold", html, fixed = TRUE)[[1L]])
  testthat::expect_lt(regexpr("dnf_threshold", html, fixed = TRUE)[[1L]], regexpr("Compute consensus spectrum", html, fixed = TRUE)[[1L]])
  library_html <- htmltools::renderTags(library_workspace_ui(function(id) paste0("library-", id), snapshot))$html
  testthat::expect_false(grepl("Pending Library Review", library_html, fixed = TRUE))
  testthat::expect_false(grepl("library-pending_table", library_html, fixed = TRUE))
  testthat::expect_false(grepl("commit_selected", library_html, fixed = TRUE))
  testthat::expect_match(library_html, "library-compound_table", fixed = TRUE)
  testthat::expect_match(library_html, "library-download_library_bundle", fixed = TRUE)
  testthat::expect_match(library_html, "Browse Library", fixed = TRUE)
  testthat::expect_false(grepl("metabolite–spectrum coverage", library_html, fixed = TRUE))
  testthat::expect_false(grepl("coverage_breakdown", library_html, fixed = TRUE))
  testthat::expect_false(grepl("compounds_without_library_spectra", library_html, fixed = TRUE))
  ms2_html <- html
  ms2_source <- paste(readLines(file.path(project_test_root, "R", "mod_ms2_processing.R")), collapse = "\n")
  testthat::expect_match(ms2_source, "Approve and write to Library", fixed = TRUE)
  testthat::expect_match(ms2_html, "Batch-approve and write to Library", fixed = TRUE)
  testthat::expect_false(grepl("send to Library Review", ms2_html, fixed = TRUE))
})

ms2_processing_test_readers <- function(fixture) {
  list(
    spectra_reader = function(project_root, candidate_match_id) data.frame(
      source_spectrum_id = fixture$source_ids, precursor_mz = c(181.0495, 181.0495),
      collision_energy = c(25, 25), retention_time_min = c(5.001, 5.002), stringsAsFactors = FALSE
    ),
    annotation_reader = function(project_root, candidate_match_id, source_spectrum_id) {
      shift <- if (source_spectrum_id == fixture$source_ids[[1L]]) 0 else 0.001
      list(peaks = data.frame(
        mz = c(50, 60, 70, 80) + shift, intensity = c(10, 20, 1000, 5000),
        formula = c("", "", "C3H2O2", "C5H4O"), formula_dppm = c(NA, NA, 1, 2)
      ))
    }
  )
}

testthat::test_that("pending MS2 processing skips units that already completed", {
  fixture <- ms2_processing_test_fixture()
  readers <- ms2_processing_test_readers(fixture)
  runner <- function(project_root, run_id, actor = "test") {
    run_ms2_processing(
      project_root, run_id, actor = actor,
      spectra_reader = readers$spectra_reader,
      annotation_reader = readers$annotation_reader,
      peak_reader = function(...) stop("peak reader should not be called")
    )
  }
  first <- run_pending_ms2_processing(fixture$snapshot$root, "positive", actor = "test", runner = runner)
  testthat::expect_equal(first$processed, 1L)
  testthat::expect_equal(first$skipped, 0L)
  second <- run_pending_ms2_processing(fixture$snapshot$root, "positive", actor = "test", runner = runner)
  testthat::expect_equal(second$processed, 0L)
  testthat::expect_equal(second$skipped, 1L)
})

testthat::test_that("filtered and final MS2 plots stay as thin sticks when peaks are sparse", {
  peaks <- data.frame(
    raw_mz = c(50, 200, 400),
    raw_intensity = c(10, 100, 50),
    processed_mz = c(50.001, 200.002, 400.003),
    processed_intensity = c(10, 100, 50),
    kept = 1L,
    fragment_formula = c("", "C8H10N4O2", ""),
    removal_reason = NA_character_,
    stringsAsFactors = FALSE
  )
  built <- plotly::plotly_build(ms2_processing_stick_plot(peaks, "filtered"))
  trace <- built$x$data[[1L]]
  testthat::expect_identical(trace$type, "scatter")
  testthat::expect_true(grepl("lines", trace$mode %||% "", fixed = TRUE))
  testthat::expect_false(identical(trace$type, "bar"))
  raw_built <- plotly::plotly_build(ms2_processing_stick_plot(peaks, "raw"))
  testthat::expect_identical(raw_built$x$data[[1L]]$type, "scatter")
  final_built <- plotly::plotly_build(ms2_processing_stick_plot(peaks, "final"))
  testthat::expect_identical(final_built$x$data[[1L]]$type, "scatter")
})

testthat::test_that("Browse Library spectrum uses thin centroid sticks, not fat bars", {
  peaks <- data.frame(
    mz = c(50, 200, 400),
    intensity = c(10, 100, 50),
    relative_intensity = c(10, 100, 50),
    fragment_formula = c("", "C8H10N4O2", ""),
    stringsAsFactors = FALSE
  )
  built <- plotly::plotly_build(library_stick_plot(peaks, "LIBSPEC0001"))
  types <- vapply(built$x$data, function(tr) tr$type %||% "", character(1L))
  testthat::expect_true(all(types %in% c("scatter", "scattergl")))
  testthat::expect_false(any(types == "bar"))
  modes <- vapply(built$x$data, function(tr) tr$mode %||% "", character(1L))
  testthat::expect_true(any(grepl("lines", modes, fixed = TRUE)))
})

testthat::test_that("before/final MS2 comparison is a thin-stick mirror plot", {
  peaks <- data.frame(
    raw_mz = c(50, 200, 400),
    raw_intensity = c(10, 100, 50),
    processed_mz = c(50.001, 200.002, 400.003),
    processed_intensity = c(10, 100, 50),
    kept = 1L,
    fragment_formula = c("", "C8H10N4O2", ""),
    removal_reason = NA_character_,
    stringsAsFactors = FALSE
  )
  built <- plotly::plotly_build(ms2_processing_mirror_plot(peaks, peaks))
  types <- vapply(built$x$data, function(tr) tr$type %||% "", character(1L))
  testthat::expect_true(all(types %in% c("scatter", "scattergl")))
  testthat::expect_false(any(types == "bar"))
  y <- unlist(lapply(built$x$data, function(tr) as.numeric(tr$y)))
  y <- y[is.finite(y)]
  testthat::expect_true(any(y > 0))
  testthat::expect_true(any(y < 0))

  noisy_peaks <- rbind(
    peaks,
    data.frame(
      raw_mz = 85.01, raw_intensity = 1, processed_mz = 85.01, processed_intensity = 1,
      kept = 0L, fragment_formula = "", removal_reason = "dynamic_noise", stringsAsFactors = FALSE
    )
  )
  default_built <- plotly::plotly_build(ms2_processing_mirror_plot(noisy_peaks, peaks))
  removed_trace <- Filter(function(tr) identical(tr$name, "Removed noise"), default_built$x$data)[[1L]]
  testthat::expect_equal(max(as.numeric(removed_trace$y), na.rm = TRUE), 10)
  ann_txt <- paste(unlist(default_built$x$layout$annotations), collapse = " ")
  testthat::expect_match(ann_txt, "1 dynamic noise", fixed = TRUE)

  linear_built <- plotly::plotly_build(ms2_processing_mirror_plot(noisy_peaks, peaks, scale = "linear"))
  linear_removed <- Filter(function(tr) identical(tr$name, "Removed noise"), linear_built$x$data)[[1L]]
  testthat::expect_equal(max(as.numeric(linear_removed$y), na.rm = TRUE), 1)
})

testthat::test_that("bulk MS2 approval skips already approved units", {
  fixture <- ms2_processing_test_fixture()
  readers <- ms2_processing_test_readers(fixture)
  runner <- function(project_root, run_id, actor = "test") {
    run_ms2_processing(
      project_root, run_id, actor = actor,
      spectra_reader = readers$spectra_reader,
      annotation_reader = readers$annotation_reader,
      peak_reader = function(...) stop("peak reader should not be called")
    )
  }
  run_pending_ms2_processing(fixture$snapshot$root, "positive", actor = "test", runner = runner)
  first <- approve_completed_ms2_processing(fixture$snapshot$root, "positive", actor = "test")
  testthat::expect_equal(first$approved, 1L)
  testthat::expect_equal(first$skipped, 0L)
  testthat::expect_equal(nrow(library_entries(fixture$snapshot$root)), 1L)
  second <- approve_completed_ms2_processing(fixture$snapshot$root, "positive", actor = "test")
  testthat::expect_equal(second$approved, 0L)
  testthat::expect_equal(second$skipped, 1L)
  testthat::expect_equal(nrow(library_entries(fixture$snapshot$root)), 1L)
})

add_second_energy_ms2_unit <- function(fixture, collision_energy = 40) {
  root <- fixture$snapshot$root
  conn <- db_connect_project(root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  ctx <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT r.id AS run_fk, rf.id AS raw_fk, m.id AS mapping_fk, it.id AS ion_target_fk, it.theoretical_mz, it.compound_fk",
      "FROM ion_peak_candidate_matches cm",
      "JOIN raw_processing_runs r ON r.id = cm.processing_run_fk",
      "JOIN raw_files rf ON rf.id = r.raw_file_fk",
      "JOIN raw_file_compound_mappings m ON m.id = cm.mapping_fk",
      "JOIN ion_targets it ON it.id = cm.ion_target_fk",
      "WHERE cm.candidate_match_id = ?"
    ),
    params = list(fixture$candidate_match_id)
  )
  next_index <- DBI::dbGetQuery(conn, "SELECT COALESCE(MAX(xcms_peak_index), 0) + 1 AS n FROM detected_chrom_peaks WHERE processing_run_fk = ?", params = list(ctx$run_fk[[1L]]))$n[[1L]]
  next_scan <- DBI::dbGetQuery(conn, "SELECT COALESCE(MAX(scan_index), 0) + 1 AS n FROM source_ms2_spectra WHERE processing_run_fk = ?", params = list(ctx$run_fk[[1L]]))$n[[1L]]
  peak_id <- next_public_id(conn, "DETECTED_PEAK")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO detected_chrom_peaks(detected_peak_id, processing_run_fk, raw_file_fk, xcms_peak_index, mz, mz_min, mz_max,",
      "apex_rt_min, rt_min, rt_max, peak_area, baseline_corrected_area, apex_intensity, signal_to_noise, peak_width_sec, gaussian_fit, quality_score, quality_status, created_at)",
      "VALUES (?, ?, ?, ?, ?, ?, ?, 5.01, 4.96, 5.06, 100000, 90000, 30000, 20, 6, 0.95, 0.95, 'qualified', ?)"
    ),
    params = list(
      peak_id, ctx$run_fk[[1L]], ctx$raw_fk[[1L]], next_index, ctx$theoretical_mz[[1L]],
      ctx$theoretical_mz[[1L]] - 0.001, ctx$theoretical_mz[[1L]] + 0.001, now
    )
  )
  peak_fk <- DBI::dbGetQuery(conn, "SELECT id FROM detected_chrom_peaks WHERE detected_peak_id = ?", params = list(peak_id))$id[[1L]]
  candidate_id <- next_public_id(conn, "PEAK_CANDIDATE")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO ion_peak_candidate_matches(candidate_match_id, processing_run_fk, mapping_fk, detected_peak_fk, ion_target_fk, reference_rt_min,",
      "mass_error_ppm, rt_error_min, match_strategy, candidate_rank, match_score, created_at)",
      "VALUES (?, ?, ?, ?, ?, 5, 0, 0.01, 'mz_and_rt', 1, 1, ?)"
    ),
    params = list(candidate_id, ctx$run_fk[[1L]], ctx$mapping_fk[[1L]], peak_fk, ctx$ion_target_fk[[1L]], now)
  )
  candidate_fk <- DBI::dbGetQuery(conn, "SELECT id FROM ion_peak_candidate_matches WHERE candidate_match_id = ?", params = list(candidate_id))$id[[1L]]
  source_id <- next_public_id(conn, "SOURCE_MS2")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO source_ms2_spectra(source_spectrum_id, processing_run_fk, raw_file_fk, scan_index, precursor_mz, precursor_charge,",
      "precursor_intensity, retention_time_min, collision_energy, total_ion_current, base_peak_intensity, created_at)",
      "VALUES (?, ?, ?, ?, ?, 1, 10000, 5.01, ?, 20000, 10000, ?)"
    ),
    params = list(source_id, ctx$run_fk[[1L]], ctx$raw_fk[[1L]], next_scan, ctx$theoretical_mz[[1L]], collision_energy, now)
  )
  source_fk <- DBI::dbGetQuery(conn, "SELECT id FROM source_ms2_spectra WHERE source_spectrum_id = ?", params = list(source_id))$id[[1L]]
  DBI::dbExecute(
    conn,
    "INSERT INTO peak_ms2_associations(candidate_match_fk, source_ms2_fk, precursor_error_ppm, rt_distance_min, association_score, is_primary, created_at) VALUES (?, ?, 0, 0.001, 1, 1, ?)",
    params = list(candidate_fk, source_fk, now)
  )
  DBI::dbDisconnect(conn)
  on.exit(NULL, add = FALSE)
  save_eic_candidate_reviews(root, candidate_id, "accepted", actor = "test")
  list(candidate_match_id = candidate_id, source_ids = source_id)
}

testthat::test_that("library commit writes unified RT and one spectrum per collision energy", {
  fixture <- ms2_processing_test_fixture()
  root <- fixture$snapshot$root
  conn <- db_connect_project(root, read_only = TRUE)
  is_id <- DBI::dbGetQuery(
    conn, "SELECT compound_id FROM compounds WHERE preferred_name = 'IS-A' AND deleted_at IS NULL"
  )$compound_id[[1L]]
  DBI::dbDisconnect(conn)
  save_rt_internal_standards(root, "positive", is_id, actor = "test")
  rt_run <- run_rt_processing(root, fixture$import_batch_id, "positive", calibration_model = "shift", actor = "test")
  testthat::expect_identical(rt_run$calibration_type, "shift")
  extra <- add_second_energy_ms2_unit(fixture, 40)
  process_unit <- function(candidate_id, source_ids, collision_energy) {
    run_id <- create_ms2_processing_run(root, candidate_id, list(protected_top_peaks = 2, minimum_retained_peaks = 2, warning_retained_peaks = 2, similarity_threshold = 0.7), actor = "test")
    run_ms2_processing(
      root, run_id, actor = "test",
      spectra_reader = function(...) data.frame(
        source_spectrum_id = source_ids, precursor_mz = rep(181.0495, length(source_ids)),
        collision_energy = rep(collision_energy, length(source_ids)),
        retention_time_min = 5 + seq_along(source_ids) * 0.001, stringsAsFactors = FALSE
      ),
      annotation_reader = function(...) list(peaks = data.frame(
        mz = c(50, 60, 70, 80), intensity = c(10, 20, 1000, 5000),
        formula = c("", "", "C3H2O2", "C5H4O"), formula_dppm = c(NA, NA, 1, 2)
      )),
      peak_reader = function(...) stop("peak reader should not be called")
    )
    review_ms2_processing_run(root, run_id, "approved", "ok", "test")
    run_id
  }
  first_run <- process_unit(fixture$candidate_match_id, fixture$source_ids, 25)
  second_run <- process_unit(extra$candidate_match_id, extra$source_ids, 40)
  committed <- commit_library_entry(root, first_run, "grouped entry", "test")
  entries <- library_entries(root)
  testthat::expect_equal(length(unique(entries$library_entry_id)), 1L)
  testthat::expect_equal(nrow(entries), 2L)
  testthat::expect_equal(sort(as.numeric(entries$collision_energy)), c(25, 40))
  testthat::expect_equal(unique(entries$unified_rt_min), 5 + (2.0 - 2.2), tolerance = 1e-8)
  msp <- tempfile(fileext = ".msp")
  conn <- db_connect_project(root)
  compound_id <- DBI::dbGetQuery(
    conn, "SELECT compound_id FROM compounds WHERE preferred_name = 'Aspirin' AND deleted_at IS NULL"
  )$compound_id[[1L]]
  DBI::dbExecute(
    conn, "UPDATE compounds SET inchikey = ? WHERE compound_id = ?",
    params = list("RYYVLZVUVIJVGH-UHFFFAOYSA-N", compound_id)
  )
  DBI::dbDisconnect(conn)
  write_library_msp(root, msp)
  text <- paste(readLines(msp, warn = FALSE), collapse = "\n")
  testthat::expect_match(text, "Retention_time: 4.8")
  testthat::expect_match(text, "InChIKey: RYYVLZVUVIJVGH-UHFFFAOYSA-N", fixed = TRUE)
  mgf <- tempfile(fileext = ".mgf")
  write_library_mgf(root, mgf)
  mgf_text <- paste(readLines(mgf, warn = FALSE), collapse = "\n")
  testthat::expect_match(mgf_text, "INCHIKEY=RYYVLZVUVIJVGH-UHFFFAOYSA-N", fixed = TRUE)
  repeated <- commit_library_entry(root, second_run, "grouped entry", "test")
  testthat::expect_identical(repeated$library_entry_id, committed$library_entry_id)
  testthat::expect_equal(length(unique(library_entries(root)$library_entry_id)), 1L)
})

testthat::test_that("library commit builds consensus from approved runs at the same collision energy", {
  fixture <- ms2_processing_test_fixture()
  root <- fixture$snapshot$root
  extra <- add_second_energy_ms2_unit(fixture, 25)
  process_unit <- function(candidate_id, source_ids) {
    run_id <- create_ms2_processing_run(
      root, candidate_id,
      list(protected_top_peaks = 2, minimum_retained_peaks = 2, warning_retained_peaks = 2, similarity_threshold = 0.7),
      actor = "test"
    )
    run_ms2_processing(
      root, run_id, actor = "test",
      spectra_reader = function(...) data.frame(
        source_spectrum_id = source_ids, precursor_mz = rep(181.0495, length(source_ids)),
        collision_energy = rep(25, length(source_ids)),
        retention_time_min = 5 + seq_along(source_ids) * 0.001, stringsAsFactors = FALSE
      ),
      annotation_reader = function(...) list(peaks = data.frame(
        mz = c(50, 60, 70, 80), intensity = c(10, 20, 1000, 5000),
        formula = c("", "", "C3H2O2", "C5H4O"), formula_dppm = c(NA, NA, 1, 2)
      )),
      peak_reader = function(...) stop("peak reader should not be called")
    )
    review_ms2_processing_run(root, run_id, "approved", "ok", "test")
    run_id
  }
  first_run <- process_unit(fixture$candidate_match_id, fixture$source_ids)
  second_run <- process_unit(extra$candidate_match_id, extra$source_ids)
  committed <- commit_library_entry(root, first_run, "same-CE consensus", "test")
  testthat::expect_true(nzchar(committed$library_spectrum_id))
  entries <- library_entries(root)
  testthat::expect_equal(length(unique(entries$library_entry_id)), 1L)
  testthat::expect_identical(entries$spectrum_type, rep("consensus", nrow(entries)))
  testthat::expect_true(all(entries$peak_count > 0))
  repeated <- commit_library_entry(root, second_run, "same-CE consensus", "test")
  testthat::expect_identical(repeated$library_entry_id, committed$library_entry_id)
})

testthat::test_that("MS2 status label gates units without batch RT", {
  testthat::expect_match(
    ms2_processing_status_label(NA, NA, rt_ready = 0),
    "Finish RT Processing for this batch first"
  )
  testthat::expect_match(
    ms2_processing_status_label(NA, NA, rt_ready = 0L),
    "Finish RT Processing for this batch first"
  )
  testthat::expect_identical(ms2_processing_status_label(NA, NA, rt_ready = 1), "Pending")
  testthat::expect_identical(ms2_processing_status_label(NA, NA, rt_ready = 1L), "Pending")
  testthat::expect_match(
    ms2_processing_status_label(NA, NA, rt_ready = integer()),
    "Finish RT Processing for this batch first"
  )
})

testthat::test_that("library coverage labels pending EIC candidates as not detected", {
  testthat::expect_identical(library_coverage_label("eic_candidate_not_accepted"), "Not detected")
  testthat::expect_identical(library_missing_reason("eic_candidate_not_accepted"), "Candidate EICs exist, but no acceptable peak was found.")
})

testthat::test_that("library summary cards show committed ions and spectra only", {
  summary <- list(
    compounds = 53L, compounds_in_library = 43L, compounds_without_library_spectrum = 10L,
    entries = 77L, spectra = 139L
  )
  cards <- htmltools::renderTags(library_summary_cards(summary))$html
  testthat::expect_match(cards, "Committed metabolites", fixed = TRUE)
  testthat::expect_match(cards, "With MS2", fixed = TRUE)
  testthat::expect_match(cards, "Without MS2", fixed = TRUE)
  testthat::expect_match(cards, "Library ions", fixed = TRUE)
  testthat::expect_match(cards, "Library spectra", fixed = TRUE)
  testthat::expect_false(grepl("Ion Targets", cards, fixed = TRUE))
  testthat::expect_false(grepl("with library spectra", cards, fixed = TRUE))
  testthat::expect_false(grepl("without library spectra", cards, fixed = TRUE))
  testthat::expect_false(grepl("Representative spectrum", cards, fixed = TRUE))
  testthat::expect_false(grepl("Library Entries", cards, fixed = TRUE))
})

testthat::test_that("library browse table keeps status, uploaded name, confirmed name, class, and committed counts", {
  rows <- data.frame(
    uploaded_name = c("Paracetamol", "1,3,7-Trimethylxanthine"),
    preferred_name = c("Acetaminophen", "Caffeine"),
    superclass = c("Benzenoids", NA_character_),
    class = c("Phenols", ""),
    library_entry_count = c(2L, 0L),
    library_spectrum_count = c(4L, 0L),
    coverage_status = c("in_library", "no_eic_found"),
    stringsAsFactors = FALSE
  )
  view <- library_browse_table(rows)
  testthat::expect_identical(
    names(view),
    c("Status", "Uploaded name", "Confirmed name", "Superclass", "Class", "Library ions", "Library spectra")
  )
  testthat::expect_identical(view$Status, c("With MS2", "Without MS2"))
  testthat::expect_identical(view[["Uploaded name"]], c("Paracetamol", "1,3,7-Trimethylxanthine"))
  testthat::expect_identical(view[["Confirmed name"]], c("Acetaminophen", "Caffeine"))
  testthat::expect_identical(view$Superclass, c("Benzenoids", "—"))
  testthat::expect_identical(view$Class, c("Phenols", "—"))
  testthat::expect_equal(view[["Library ions"]], c(2, 0))
  testthat::expect_equal(view[["Library spectra"]], c(4, 0))
})

testthat::test_that("library browse table keeps the header visible while scrolling rows", {
  view <- library_browse_table(data.frame(
    preferred_name = c("Acetaminophen", "Caffeine"),
    superclass = c("Benzenoids", NA_character_),
    class = c("Phenols", ""),
    library_entry_count = c(2L, 0L),
    library_spectrum_count = c(4L, 0L),
    stringsAsFactors = FALSE
  ))
  widget <- library_browse_datatable(view)
  testthat::expect_identical(widget$x$options$scrollY, "60vh")
})

testthat::test_that("library compound detail shows identity, committed ions, or missing reason", {
  missing <- data.frame(
    uploaded_name = "1,3,7-Trimethylxanthine",
    preferred_name = "Caffeine",
    compound_id = "CMP-1",
    molecular_formula = "C8H10N4O2",
    monoisotopic_mass = 194.08,
    cas_id = NA_character_,
    pubchem_cid = NA_character_,
    inchikey = NA_character_,
    superclass = "Organic compounds",
    class = "Xanthines",
    coverage_status = "no_eic_found",
    stringsAsFactors = FALSE
  )
  missing_html <- htmltools::renderTags(library_compound_detail_ui(function(id) id, missing, data.frame()))$html
  testthat::expect_match(missing_html, "Caffeine", fixed = TRUE)
  testthat::expect_match(missing_html, "1,3,7-Trimethylxanthine", fixed = TRUE)
  testthat::expect_match(missing_html, "Uploaded name", fixed = TRUE)
  testthat::expect_match(missing_html, "Confirmed name", fixed = TRUE)
  testthat::expect_match(missing_html, "Organic compounds", fixed = TRUE)
  testthat::expect_match(missing_html, "Xanthines", fixed = TRUE)
  testthat::expect_match(missing_html, "No MS2", fixed = TRUE)
  testthat::expect_match(missing_html, "no passing EIC was found", fixed = TRUE)

  present <- missing
  present$coverage_status <- "in_library"
  entries <- data.frame(
    library_spectrum_id = "LS1",
    library_entry_id = "LE1",
    ion_mode = "positive",
    adduct = "[M+H]+",
    collision_energy = 20,
    observed_rt_min = 4.12,
    unified_rt_min = NA_real_,
    spectrum_type = "consensus",
    observed_precursor_mz = 195.0876,
    source_spectrum_count = 2L,
    peak_count = 10L,
    qc_status = "pass",
    committed_at = "2026-01-01",
    stringsAsFactors = FALSE
  )
  present_html <- htmltools::renderTags(library_compound_detail_ui(function(id) id, present, entries))$html
  testthat::expect_match(present_html, "Library ions", fixed = TRUE)
  testthat::expect_match(present_html, "[M+H]+", fixed = TRUE)
  testthat::expect_match(present_html, "ESI+", fixed = TRUE)
  testthat::expect_match(present_html, "library_spectrum_id", fixed = TRUE)
})

testthat::test_that("library summary counts ion targets by adduct not library entries", {
  snapshot <- create_project(new_test_parent(), "Library ion counts", ion_modes = c("positive", "negative"))
  gradient <- data.frame(
    time_min = c(0, 10), mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95), flow_rate_ml_min = c(0.3, 0.3)
  )
  save_method_configuration(
    snapshot$root,
    list(column_name = "Test", mobile_phase_a = "Water", mobile_phase_b = "ACN", runtime_min = 10),
    c("positive", "negative"), gradient,
    list(
      positive = list(instrument_model = "Test MS", acquisition_type = "DDA", ms1_min_mz = 50, ms1_max_mz = 1000),
      negative = list(instrument_model = "Test MS", acquisition_type = "DDA", ms1_min_mz = 50, ms1_max_mz = 1000)
    )
  )
  compound_id <- commit_standard_record(snapshot$root, "Caffeine")$compound_id
  conn <- db_connect_project(snapshot$root)
  DBI::dbExecute(
    conn,
    "UPDATE compounds SET molecular_formula = ?, monoisotopic_mass = ?, updated_at = ? WHERE compound_id = ?",
    params = list("C8H10N4O2", 194.080376, utc_now(), compound_id)
  )
  DBI::dbDisconnect(conn)
  save_ion_targets(snapshot$root, "positive", compound_id, c("[M+H]+", "[M+Na]+", "[M+NH4]+", "[M+K]+"))
  save_ion_targets(snapshot$root, "negative", compound_id, c("[M-H]-", "[M+Cl]-"))
  summary <- library_summary(snapshot$root)
  testthat::expect_identical(summary$compounds, 1L)
  testthat::expect_identical(summary$ion_targets, 6L)
  testthat::expect_identical(summary$positive_ion_targets, 4L)
  testthat::expect_identical(summary$negative_ion_targets, 2L)
  testthat::expect_identical(summary$entries, 0L)
  testthat::expect_identical(summary$spectra, 0L)
  testthat::expect_identical(summary$positive_entries, 0L)
  testthat::expect_identical(summary$negative_entries, 0L)
})

testthat::test_that("pending MS2 processing skips units without batch RT", {
  fixture <- ms2_processing_test_fixture(with_rt = FALSE)
  result <- run_pending_ms2_processing(
    fixture$snapshot$root, "positive", actor = "test",
    runner = function(...) stop("should not run")
  )
  testthat::expect_equal(result$processed, 0L)
  testthat::expect_equal(result$failed, 0L)
  testthat::expect_equal(result$skipped, 1L)
})

testthat::test_that("MS2 processing is blocked until the raw-file batch has a current RT run", {
  fixture <- ms2_processing_test_fixture(with_rt = FALSE)
  root <- fixture$snapshot$root
  testthat::expect_error(
    create_ms2_processing_run(root, fixture$candidate_match_id, actor = "test"),
    "RT Processing"
  )
  units_before <- ms2_processing_units(root, "positive")
  testthat::expect_equal(nrow(units_before), 1L)
  testthat::expect_equal(as.integer(units_before$rt_ready[[1L]]), 0L)

  is_id <- add_rt_is_compound(root, "IS-A", "C8H10N4O2", 194.080376, 2.0, 2.2)
  save_rt_internal_standards(root, "positive", is_id, actor = "test")
  save_rt_reference_rts(root, "positive", stats::setNames(2.0, is_id), actor = "test")
  run_rt_processing(root, fixture$import_batch_id, "positive", calibration_model = "shift", actor = "test")

  run_id <- create_ms2_processing_run(root, fixture$candidate_match_id, actor = "test")
  testthat::expect_match(run_id, "^MPR")
  units_after <- ms2_processing_units(root, "positive")
  testthat::expect_equal(nrow(units_after), 1L)
  testthat::expect_equal(as.integer(units_after$rt_ready[[1L]]), 1L)
})

testthat::test_that("an identity RT run unlocks MS2 without internal standards", {
  fixture <- ms2_processing_test_fixture(with_rt = FALSE)
  root <- fixture$snapshot$root
  testthat::expect_error(
    create_ms2_processing_run(root, fixture$candidate_match_id, actor = "test"),
    "RT Processing"
  )
  identity_run <- run_rt_identity(root, fixture$import_batch_id, "positive", actor = "test")
  testthat::expect_identical(identity_run$calibration_type, "identity")
  units <- ms2_processing_units(root, "positive")
  testthat::expect_equal(as.integer(units$rt_ready[[1L]]), 1L)
  run_id <- create_ms2_processing_run(root, fixture$candidate_match_id, actor = "test")
  testthat::expect_match(run_id, "^MPR")
})

testthat::test_that("Accept MS2-only candidates remain eligible for MS2 processing", {
  fixture <- ms2_processing_test_fixture()
  root <- fixture$snapshot$root
  save_eic_candidate_reviews(root, fixture$candidate_match_id, "accepted_ms2_only", actor = "test")
  units <- ms2_processing_units(root, "positive")
  testthat::expect_true(fixture$candidate_match_id %in% units$candidate_match_id)
  run_id <- create_ms2_processing_run(root, fixture$candidate_match_id, actor = "test")
  testthat::expect_match(run_id, "^MPR")
})

testthat::test_that("library commit RT fallback excludes Accept MS2-only observations", {
  testthat::expect_equal(
    library_commit_observed_rt(NA_real_, c(5.0, 9.9), c("accepted", "accepted_ms2_only")),
    5.0
  )
  testthat::expect_true(is.na(library_commit_observed_rt(NA_real_, 9.9, "accepted_ms2_only")))
  testthat::expect_equal(library_commit_observed_rt(4.2, c(5.0, 9.9), c("accepted", "accepted")), 4.2)

  fixture <- ms2_processing_test_fixture(with_rt = FALSE)
  root <- fixture$snapshot$root
  extra <- add_second_energy_ms2_unit(fixture, 40)
  save_eic_candidate_reviews(root, extra$candidate_match_id, "accepted_ms2_only", actor = "test")
  run_rt_identity(root, fixture$import_batch_id, "positive", actor = "test")
  process_unit <- function(candidate_id, source_ids, collision_energy) {
    run_id <- create_ms2_processing_run(
      root, candidate_id,
      list(protected_top_peaks = 2, minimum_retained_peaks = 2, warning_retained_peaks = 2, similarity_threshold = 0.7),
      actor = "test"
    )
    run_ms2_processing(
      root, run_id, actor = "test",
      spectra_reader = function(...) data.frame(
        source_spectrum_id = source_ids, precursor_mz = rep(181.0495, length(source_ids)),
        collision_energy = rep(collision_energy, length(source_ids)),
        retention_time_min = 5 + seq_along(source_ids) * 0.001, stringsAsFactors = FALSE
      ),
      annotation_reader = function(...) list(peaks = data.frame(
        mz = c(50, 60, 70, 80), intensity = c(10, 20, 1000, 5000),
        formula = c("", "", "C3H2O2", "C5H4O"), formula_dppm = c(NA, NA, 1, 2)
      )),
      peak_reader = function(...) stop("peak reader should not be called")
    )
    review_ms2_processing_run(root, run_id, "approved", "ok", "test")
    run_id
  }
  first_run <- process_unit(fixture$candidate_match_id, fixture$source_ids, 25)
  process_unit(extra$candidate_match_id, extra$source_ids, 40)
  conn <- db_connect_project(root)
  DBI::dbExecute(conn, "DELETE FROM unified_retention_times")
  DBI::dbExecute(conn, "UPDATE library_entries SET status = 'superseded', updated_at = ?", params = list(utc_now()))
  DBI::dbDisconnect(conn)
  commit_library_entry(root, first_run, "ms2 only fallback", "test")
  entries <- library_entries(root)
  testthat::expect_equal(unique(entries$observed_rt_min), 5)
})

