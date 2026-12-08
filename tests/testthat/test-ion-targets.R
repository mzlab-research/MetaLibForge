ion_test_project <- function(name = "Ion targets", ion_modes = c("positive", "negative"),
                             ms1_min_mz = 70, ms1_max_mz = 1000, runtime_min = 10,
                             adducts = NULL) {
  snapshot <- create_project(new_test_parent(), name, ion_modes = ion_modes)
  gradient <- data.frame(
    time_min = c(0, runtime_min), mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95), flow_rate_ml_min = c(0.3, 0.3)
  )
  ms_methods <- stats::setNames(lapply(ion_modes, function(mode) {
    method <- list(instrument_model = "Test MS", acquisition_type = "Full scan",
                   ms1_min_mz = ms1_min_mz, ms1_max_mz = ms1_max_mz)
    if (!is.null(adducts)) method$adducts <- adducts
    method
  }), ion_modes)
  save_method_configuration(
    snapshot$root,
    list(column_name = "Test column", mobile_phase_a = "Water", mobile_phase_b = "ACN", runtime_min = runtime_min),
    ion_modes, gradient, ms_methods
  )
  project_snapshot(snapshot$root)
}

ion_test_compound <- function(project_root, name, formula = NULL, mass = NULL) {
  committed <- commit_standard_record(project_root, name)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbExecute(
    conn,
    "UPDATE compounds SET molecular_formula = ?, monoisotopic_mass = ?, updated_at = ? WHERE compound_id = ?",
    params = list(db_text(formula), db_number(mass), utc_now(), committed$compound_id)
  )
  committed$compound_id
}

testthat::test_that("migration 008 enforces one active reference RT per mode", {
  snapshot <- ion_test_project("Ion RT uniqueness", ion_modes = "positive")
  compound_id <- ion_test_compound(snapshot$root, "Caffeine", "C8H10N4O2", 194.080376)
  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  ids <- DBI::dbGetQuery(conn, "SELECT id FROM compounds WHERE compound_id = ?", params = list(compound_id))$id[[1L]]
  method_id <- db_get_active_method(conn)$id[[1L]]
  now <- utc_now()
  DBI::dbExecute(
    conn,
    paste("INSERT INTO reference_retention_times(reference_rt_id, compound_fk, method_config_fk, ion_mode, reference_rt_min, created_at, updated_at)",
          "VALUES ('RRT900001', ?, ?, 'positive', 3.2, ?, ?)"),
    params = list(ids, method_id, now, now)
  )
  testthat::expect_error(
    DBI::dbExecute(
      conn,
      paste("INSERT INTO reference_retention_times(reference_rt_id, compound_fk, method_config_fk, ion_mode, reference_rt_min, created_at, updated_at)",
            "VALUES ('RRT900002', ?, ?, 'positive', 3.3, ?, ?)"),
      params = list(ids, method_id, now, now)
    ),
    "UNIQUE"
  )
})

testthat::test_that("common positive and negative adducts use MetaboCoreUtils", {
  snapshot <- ion_test_project("Ion calculations")
  compound_id <- ion_test_compound(snapshot$root, "Caffeine", "C8H10N4O2", 194.080376)
  positive <- preview_ion_targets(snapshot$root, "positive", compound_id, c("[M+H]+", "[M+Na]+"))
  negative <- preview_ion_targets(snapshot$root, "negative", compound_id, c("[M-H]-", "[M+Cl]-"))
  testthat::expect_equal(positive$theoretical_mz, c(195.087652, 217.069594), tolerance = 1e-5)
  testthat::expect_equal(negative$theoretical_mz, c(193.073100, 229.049776), tolerance = 1e-5)
  testthat::expect_identical(positive$ion_formula, c("[C8H11N4O2]+", "[C8H10N4NaO2]+"))
  testthat::expect_true(all(positive$calculation_engine == "MetaboCoreUtils"))
  testthat::expect_true(all(positive$rule_version == "common-adducts-v1"))
})

testthat::test_that("exact mass without formula still generates ion targets", {
  snapshot <- ion_test_project("Ion mass fallback", ion_modes = "positive")
  compound_id <- ion_test_compound(snapshot$root, "Mass only", formula = NULL, mass = 194.080376)
  preview <- preview_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+")
  testthat::expect_identical(preview$status, "new_target")
  testthat::expect_equal(
    preview$theoretical_mz,
    as.numeric(MetaboCoreUtils::mass2mz(194.080376, "[M+H]+")),
    tolerance = 1e-5
  )
  testthat::expect_true(is.na(preview$ion_formula) || !nzchar(preview$ion_formula))
  saved <- save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+")
  testthat::expect_identical(saved$inserted, 1L)
})

testthat::test_that("formula calculated mass wins when stored mass conflicts", {
  snapshot <- ion_test_project("Ion formula wins", ion_modes = "positive")
  compound_id <- ion_test_compound(snapshot$root, "Conflict", "C8H10N4O2", 200)
  preview <- preview_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+")
  testthat::expect_match(preview$message, "formula-calculated")
  testthat::expect_equal(
    preview$theoretical_mz,
    as.numeric(MetaboCoreUtils::formula2mz("C8H10N4O2", "[M+H]+")),
    tolerance = 1e-5
  )
  testthat::expect_false(isTRUE(all.equal(
    preview$theoretical_mz,
    as.numeric(MetaboCoreUtils::mass2mz(200, "[M+H]+")),
    tolerance = 1e-3
  )))
})

testthat::test_that("adduct catalog covers common single-charge adducts and RMassBank note", {
  positive <- ion_target_adduct_catalog("positive")
  negative <- ion_target_adduct_catalog("negative")
  testthat::expect_true(all(c("[M+H]+", "[M+Na]+", "[M+NH4]+", "[M+K]+", "[M+Li]+", "[M]+") %in% rownames(positive)))
  testthat::expect_true(all(c("[M-H]-", "[M+Cl]-", "[M+CHO2]-", "[M+C2H3O2]-", "[M]-") %in% rownames(negative)))
  testthat::expect_identical(rownames(positive)[positive$default], "[M+H]+")
  testthat::expect_identical(rownames(negative)[negative$default], "[M-H]-")
  html <- htmltools::renderTags(ms_method_fields(function(id) id, "positive"))$html
  testthat::expect_match(html, "RMassBank", fixed = TRUE)
  testthat::expect_match(html, "[M+NH4]+", fixed = TRUE)
})

testthat::test_that("formula and RT blockers are returned before persistence", {
  snapshot <- ion_test_project("Ion blockers", ion_modes = "positive", runtime_min = 10)
  missing <- ion_test_compound(snapshot$root, "Unknown")
  missing_preview <- preview_ion_targets(snapshot$root, "positive", missing, "[M+H]+")
  testthat::expect_identical(missing_preview$status, "error")
  testthat::expect_match(missing_preview$message, "Missing formula")
  testthat::expect_error(save_ion_targets(snapshot$root, "positive", missing, "[M+H]+"), "Blocking issues")

  caffeine <- ion_test_compound(snapshot$root, "Caffeine", "C8H10N4O2", 194.080376)
  invalid_rt <- stats::setNames(10.5, caffeine)
  rt_preview <- preview_ion_targets(snapshot$root, "positive", caffeine, "[M+H]+", invalid_rt)
  testthat::expect_identical(rt_preview$status, "error")
  testthat::expect_match(rt_preview$message, "exceeds method runtime")
  text_rt <- preview_ion_targets(snapshot$root, "positive", caffeine, "[M+H]+", stats::setNames("unknown", caffeine))
  testthat::expect_identical(text_rt$status, "error")
  testthat::expect_match(text_rt$message, "RT must")
})

testthat::test_that("RT and new targets save atomically and repeated generation preserves IDs", {
  snapshot <- ion_test_project("Ion save", ion_modes = "positive")
  compound_id <- ion_test_compound(snapshot$root, "Caffeine", "C8H10N4O2", 194.080376)
  rt <- stats::setNames(6.12, compound_id)
  first <- save_ion_targets(snapshot$root, "positive", compound_id, c("[M+H]+", "[M+Na]+"), rt, actor = "tester")
  testthat::expect_identical(first$inserted, 2L)
  testthat::expect_identical(first$rt_actions$created, 1L)
  testthat::expect_equal(first$project$counts$ion_targets, 2)

  second <- save_ion_targets(snapshot$root, "positive", compound_id, c("[M+H]+", "[M+Na]+"), rt, actor = "tester")
  testthat::expect_identical(second$inserted, 0L)
  testthat::expect_identical(second$skipped_existing, 2L)
  testthat::expect_identical(second$rt_actions$unchanged, 1L)

  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  targets <- DBI::dbGetQuery(conn, "SELECT ion_target_id, theoretical_mz, calculation_version, rule_version FROM ion_targets")
  rts <- DBI::dbGetQuery(conn, "SELECT reference_rt_id, reference_rt_min, source_type FROM reference_retention_times")
  audits <- DBI::dbGetQuery(conn, "SELECT event_type FROM audit_events WHERE event_type LIKE 'ion_targets_%' OR event_type LIKE 'reference_rt_%'")
  DBI::dbDisconnect(conn)
  testthat::expect_identical(nrow(targets), 2L)
  testthat::expect_true(all(grepl("^ION[0-9]{6}$", targets$ion_target_id)))
  testthat::expect_identical(nrow(rts), 1L)
  testthat::expect_equal(rts$reference_rt_min, 6.12)
  testthat::expect_identical(rts$source_type, "manual")
  testthat::expect_true(all(c("reference_rt_created", "ion_targets_generated") %in% audits$event_type))

  blank <- stats::setNames("", compound_id)
  third <- save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+", blank, actor = "tester")
  testthat::expect_identical(third$inserted, 0L)
  after_blank <- ion_target_workspace(snapshot$root, "positive")
  testthat::expect_equal(after_blank$compounds$reference_rt_min, 6.12)
})

testthat::test_that("positive and negative reference RT values remain independent", {
  snapshot <- ion_test_project("Ion mode RT")
  compound_id <- ion_test_compound(snapshot$root, "Caffeine", "C8H10N4O2", 194.080376)
  save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+", stats::setNames(6.12, compound_id))
  save_ion_targets(snapshot$root, "negative", compound_id, "[M-H]-", stats::setNames(6.08, compound_id))
  testthat::expect_equal(ion_target_workspace(snapshot$root, "positive")$compounds$reference_rt_min, 6.12)
  testthat::expect_equal(ion_target_workspace(snapshot$root, "negative")$compounds$reference_rt_min, 6.08)
})

testthat::test_that("warnings cover MS1 range, formula mass mismatch and near-mass collisions", {
  snapshot <- ion_test_project("Ion warnings", ion_modes = "positive", ms1_min_mz = 200, ms1_max_mz = 1000)
  first <- ion_test_compound(snapshot$root, "Caffeine A", "C8H10N4O2", 190)
  second <- ion_test_compound(snapshot$root, "Caffeine B", "C8H10N4O2", 194.080376)
  preview <- preview_ion_targets(snapshot$root, "positive", c(first, second), "[M+H]+")
  testthat::expect_true(all(preview$status == "new_target"))
  testthat::expect_true(all(grepl("outside the current MS1 range", preview$message)))
  testthat::expect_match(preview$message[[1L]], "Stored mass does not match the formula-calculated mass")
  testthat::expect_true(all(grepl("Within 5 ppm", preview$message)))
})

testthat::test_that("peak matching uses method adducts and is always mz only", {
  snapshot <- ion_test_project("Match adducts", ion_modes = "positive",
                               adducts = c("[M+H]+", "[M+Na]+"))
  compound_id <- ion_test_compound(snapshot$root, "Caffeine", "C8H10N4O2", 194.080376)
  raw_source <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", raw_source)
  imported <- import_raw_file(snapshot$root, raw_source, "positive", sample_name = "ADD-QC")
  save_raw_file_mapping(snapshot$root, imported$raw_file_id, compound_id)
  ensured <- ensure_mapped_ion_targets(snapshot$root, imported$raw_file_id)
  testthat::expect_equal(sort(unique(ensured$adduct)), c("[M+H]+", "[M+Na]+"))
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  raw_fk <- DBI::dbGetQuery(conn, "SELECT id FROM raw_files WHERE raw_file_id = ?", params = list(imported$raw_file_id))$id[[1L]]
  targets <- raw_processing_target_rows(conn, raw_fk)
  testthat::expect_equal(sort(unique(targets$adduct)), c("[M+H]+", "[M+Na]+"))
  peaks <- data.frame(
    id = 1L, mz = targets$theoretical_mz[[1L]], apex_rt_min = 5,
    quality_status = "qualified", quality_score = 1, apex_intensity = 1000
  )
  matched <- match_detected_peaks(peaks, targets, list(match_ppm = 10, rt_window_min = 0.1))
  testthat::expect_true(nrow(matched) >= 1L)
  testthat::expect_true(all(matched$match_strategy == "mz_only"))
})
