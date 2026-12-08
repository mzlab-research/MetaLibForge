raw_test_project <- function(name = "Raw processing", ion_modes = c("positive", "negative"), runtime_min = 18) {
  snapshot <- create_project(new_test_parent(), name, ion_modes = ion_modes)
  gradient <- data.frame(
    time_min = c(0, runtime_min), mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95), flow_rate_ml_min = c(0.3, 0.3)
  )
  methods <- stats::setNames(lapply(ion_modes, function(mode) {
    list(instrument_model = "Test MS", acquisition_type = "DDA", ms1_min_mz = 50, ms1_max_mz = 1000)
  }), ion_modes)
  save_method_configuration(
    snapshot$root,
    list(column_name = "Test", mobile_phase_a = "Water", mobile_phase_b = "ACN", runtime_min = runtime_min),
    ion_modes, gradient, methods
  )
}

raw_test_compound <- function(project_root, name, formula, mass) {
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

testthat::test_that("raw file helpers accept mzML and mzXML and parse acquisition labels", {
  testthat::expect_identical(raw_file_format("sample.mzML"), "mzML")
  testthat::expect_identical(raw_file_format("sample.MZXML"), "mzXML")
  testthat::expect_error(raw_file_format("sample.raw"), "mzML or mzXML")

  labels <- raw_file_sample_labels("Mix_A_NCE25.mzXML")
  testthat::expect_identical(labels$sample_name, "Mix_A_NCE25")
  testthat::expect_identical(labels$acquisition_label, "Mix_A_NCE25")
  testthat::expect_identical(labels$sample_group, "Mix_A")
})

testthat::test_that("Mix A–F demo uses the upload schema and mapping template", {
  standards_path <- file.path(project_test_root, "demo", "round2_mix_af", "round2_mix_af_compounds.csv")
  mapping_path <- file.path(project_test_root, "demo", "round2_mix_af", "round2_mix_af_raw_mapping.csv")
  reference_path <- file.path(project_test_root, "demo", "database_construction", "demo_peak_matching_reference.csv")

  parsed <- read_standard_upload(standards_path)
  testthat::expect_identical(names(parsed$data), standards_template_fields())
  testthat::expect_identical(parsed$row_count, 167L)
  testthat::expect_length(parsed$unknown_columns, 0L)
  testthat::expect_length(parsed$missing_columns, 0L)

  mapping <- utils::read.csv(mapping_path, check.names = FALSE, stringsAsFactors = FALSE)
  testthat::expect_identical(names(mapping), names(raw_mapping_template()))
  testthat::expect_identical(nrow(mapping), 684L)
  testthat::expect_setequal(unique(mapping$ion_mode), c("positive", "negative"))
  testthat::expect_setequal(unique(mapping$compound_name), parsed$data$name)
  testthat::expect_identical(length(unique(mapping$compound_name)), parsed$row_count)

  index_path <- file.path(project_test_root, "demo", "round2_mix_af", "round2_mix_af_compound_index.csv")
  index <- utils::read.csv(index_path, check.names = FALSE, stringsAsFactors = FALSE)
  testthat::expect_identical(nrow(index), parsed$row_count)
  testthat::expect_identical(index$source_name, parsed$data$name)
  testthat::expect_identical(index$upload_name, parsed$data$name)

  if (file.exists(reference_path)) {
    reference <- utils::read.csv(reference_path, check.names = FALSE, stringsAsFactors = FALSE, na.strings = "")
    testthat::expect_identical(nrow(reference), 344L)
    testthat::expect_setequal(unique(reference$ion_mode), c("positive", "negative"))
    testthat::expect_equal(sum(is.na(reference$reference_rt_min)), 102L)
    testthat::expect_true(all(reference$matching_scenario[is.na(reference$reference_rt_min)] == "mz_only"))
  }
})

testthat::test_that("demo mzXML metadata are indexed in minutes", {
  testthat::skip_if_not_installed("mzR")
  source_file <- file.path(project_test_root, "demo", "database_construction", "POS", "Mix_A_NCE25.mzXML")
  testthat::skip_if_not(file.exists(source_file), "database construction demo is unavailable")

  metadata <- read_raw_file_metadata(source_file)
  testthat::expect_identical(metadata$file_format, "mzXML")
  testthat::expect_identical(metadata$ion_mode, "positive")
  testthat::expect_identical(metadata$sample_group, "Mix_A")
  testthat::expect_identical(metadata$scan_count, 6475L)
  testthat::expect_identical(metadata$ms1_scan_count, 591L)
  testthat::expect_identical(metadata$ms2_scan_count, 5884L)
  testthat::expect_equal(metadata$start_rt_min, 0.5049533, tolerance = 1e-6)
  testthat::expect_equal(metadata$end_rt_min, 17.00367, tolerance = 1e-5)
  testthat::expect_identical(metadata$instrument_model, "Q Exactive")
  testthat::expect_equal(metadata$collision_energies, 25)
  testthat::expect_identical(metadata$validation_status, "warning")
})

testthat::test_that("real demo mzXML imports with metadata and rejects duplicate checksum", {
  testthat::skip_if_not_installed("mzR")
  source_file <- file.path(project_test_root, "demo", "database_construction", "POS", "Mix_A_NCE25.mzXML")
  testthat::skip_if_not(file.exists(source_file), "database construction demo is unavailable")

  parent <- new_test_parent()
  snapshot <- create_project(parent, "Raw Demo", ion_modes = c("positive", "negative"))
  imported <- import_raw_file(snapshot$root, source_file, inspect_metadata = TRUE)
  testthat::expect_identical(imported$ion_mode, "positive")
  testthat::expect_true(file.exists(file.path(snapshot$root, imported$relative_path)))

  workspace <- raw_file_workspace(snapshot$root)
  testthat::expect_identical(workspace$summary$raw_files, 1L)
  testthat::expect_identical(workspace$summary$ms1_scans, 591L)
  testthat::expect_identical(workspace$summary$ms2_scans, 5884L)
  testthat::expect_identical(workspace$files$file_format[[1L]], "mzXML")
  testthat::expect_error(import_raw_file(snapshot$root, source_file, inspect_metadata = TRUE), "already imported")
})

testthat::test_that("raw files cannot be imported into a disabled ion mode", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Positive only", ion_modes = "positive")
  source_file <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", source_file)
  testthat::expect_error(import_raw_file(snapshot$root, source_file, "negative"), "does not enable")
})

testthat::test_that("selected raw file detail renders processing status", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Raw detail", ion_modes = "positive")
  source_file <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", source_file)
  invisible(import_raw_file(snapshot$root, source_file, "positive", sample_name = "QC-01"))

  shiny::testServer(
    mod_raw_files_server,
    args = list(current_project = shiny::reactive(snapshot), refresh_project = function() NULL),
    {
      session$setInputs(file_table_rows_selected = 1L)
      session$flushReact()
      html <- output$file_detail$html
      testthat::expect_match(html, "QC-01", fixed = TRUE)
      testthat::expect_match(html, "XCMS has not run", fixed = TRUE)
      testthat::expect_false(grepl("not an exported object", html, fixed = TRUE))
    }
  )
})

testthat::test_that("raw file manual mapping uses a searchable checkbox table", {
  snapshot <- raw_test_project("Raw mapping UI", ion_modes = "positive", runtime_min = 18)
  compound_id <- raw_test_compound(snapshot$root, "Caffeine", "C8H10N4O2", 194.080376)
  save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+")
  source_file <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", source_file)
  imported <- import_raw_file(snapshot$root, source_file, "positive", sample_name = "QC-pos")

  ui_html <- htmltools::renderTags(raw_files_workspace_ui(function(id) paste0("raw-", id), snapshot))$html
  testthat::expect_match(ui_html, "raw-mapping_compound_table", fixed = TRUE)
  testthat::expect_match(ui_html, "raw-select_filtered_mappings", fixed = TRUE)
  testthat::expect_match(ui_html, "raw-clear_mapping_selection", fixed = TRUE)
  testthat::expect_match(ui_html, "Add to this raw file", fixed = TRUE)
  testthat::expect_false(grepl("mapping_compounds", ui_html, fixed = TRUE))

  shiny::testServer(
    mod_raw_files_server,
    args = list(current_project = shiny::reactive(snapshot), refresh_project = function() NULL),
    {
      session$setInputs(file_table_rows_selected = 1L)
      session$flushReact()
      current_html <- output$mapping_current_file$html
      testthat::expect_match(current_html, imported$raw_file_id, fixed = TRUE)
      testthat::expect_match(current_html, "QC-pos", fixed = TRUE)
      table_payload <- as.character(output$mapping_compound_table)
      testthat::expect_match(table_payload, compound_id, fixed = TRUE)
      testthat::expect_match(table_payload, "Caffeine", fixed = TRUE)
    }
  )
})

testthat::test_that("saving a raw file mapping refreshes the open project snapshot", {
  snapshot <- raw_test_project("Raw mapping refresh", ion_modes = "positive", runtime_min = 18)
  compound_id <- raw_test_compound(snapshot$root, "Caffeine", "C8H10N4O2", 194.080376)
  save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+")
  source_file <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", source_file)
  import_raw_file(snapshot$root, source_file, "positive", sample_name = "QC-pos")

  refreshed <- 0L
  shiny::testServer(
    mod_raw_files_server,
    args = list(
      current_project = shiny::reactive(snapshot),
      refresh_project = function() refreshed <<- refreshed + 1L
    ),
    {
      session$setInputs(file_table_rows_selected = 1L)
      session$flushReact()
      session$setInputs(mapping_checked_ids = compound_id, save_mapping = 1L)
      session$flushReact()
      testthat::expect_identical(refreshed, 1L)
    }
  )
})

testthat::test_that("Raw File Overview supports multi-selection while mapping remains single-file", {
  snapshot <- create_project(new_test_parent(), "Raw multi-select", ion_modes = "positive")
  for (name in c("A.mzML", "B.mzML")) {
    source_file <- tempfile(fileext = ".mzML")
    writeLines(paste0("<mzML>", name, "</mzML>"), source_file)
    import_raw_file(snapshot$root, source_file, "positive", sample_name = tools::file_path_sans_ext(name))
  }
  shiny::testServer(
    mod_raw_files_server,
    args = list(current_project = shiny::reactive(snapshot), refresh_project = function() NULL),
    {
      session$setInputs(file_table_rows_selected = c(1L, 2L))
      session$flushReact()
      testthat::expect_match(output$mapping_current_file$html, "Multiple Raw Files are selected", fixed = TRUE)
      testthat::expect_match(output$mapping_selection_note$html, "Selected 2 files", fixed = TRUE)
      testthat::expect_match(as.character(output$mapping_compound_table), "For manual mapping, select only one file", fixed = TRUE)
    }
  )
})

testthat::test_that("raw file mapping lists approved compounds without ion targets", {
  snapshot <- create_project(new_test_parent(), "Map without targets", ion_modes = "positive")
  compound_id <- commit_standard_record(snapshot$root, "NoTargetYet")$compound_id
  source_file <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", source_file)
  imported <- import_raw_file(snapshot$root, source_file, "positive", sample_name = "MAP-QC")
  available <- raw_mapping_compounds(snapshot$root, imported$raw_file_id)
  testthat::expect_true(compound_id %in% available$compound_id)
})

testthat::test_that("raw file mapping is mode aware and remains replaceable", {
  snapshot <- raw_test_project("Raw mapping", ion_modes = c("positive", "negative"), runtime_min = 18)
  compound_id <- raw_test_compound(snapshot$root, "Caffeine", "C8H10N4O2", 194.080376)
  save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+")
  source_file <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", source_file)
  imported <- import_raw_file(snapshot$root, source_file, "positive", sample_name = "QC-pos")

  available <- raw_mapping_compounds(snapshot$root, imported$raw_file_id)
  testthat::expect_identical(available$compound_id, compound_id)
  testthat::expect_identical(available$mapped, 0L)
  save_raw_file_mapping(snapshot$root, imported$raw_file_id, compound_id)
  testthat::expect_identical(raw_mapping_compounds(snapshot$root, imported$raw_file_id)$mapped, 1L)
  save_raw_file_mapping(snapshot$root, imported$raw_file_id, character())
  testthat::expect_identical(raw_mapping_compounds(snapshot$root, imported$raw_file_id)$mapped, 0L)
})

testthat::test_that("candidate matching is always mz only", {
  peaks <- data.frame(
    id = 1:3, mz = c(100.0005, 100.0002, 110), apex_rt_min = c(5.02, 7, 5),
    rt_min = c(4.9, 6.9, 4.9), rt_max = c(5.1, 7.1, 5.1), apex_intensity = c(1e5, 2e5, 1e5),
    quality_score = c(.9, .8, .9), quality_status = "qualified"
  )
  targets <- data.frame(
    mapping_fk = c(1L, 1L), ion_target_fk = c(1L, 2L), theoretical_mz = c(100, 100),
    reference_rt_min = c(5, NA_real_)
  )
  matched <- match_detected_peaks(peaks, targets, raw_processing_defaults())
  testthat::expect_identical(nrow(matched), 4L)
  testthat::expect_true(all(matched$match_strategy == "mz_only"))
  for (fk in c(1L, 2L)) {
    rows <- matched[matched$ion_target_fk == fk, ]
    testthat::expect_identical(nrow(rows), 2L)
    testthat::expect_equal(rows$candidate_rank, c(1L, 2L))
    testthat::expect_true(all(is.na(rows$reference_rt_min)))
    testthat::expect_true(all(is.na(rows$rt_error_min)))
  }
})

testthat::test_that("processing run schema and IDs support versioned peak results", {
  snapshot <- create_project(new_test_parent(), "Raw schema", ion_modes = "positive")
  source_file <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", source_file)
  imported <- import_raw_file(snapshot$root, source_file, "positive")
  run_id <- create_raw_processing_run(snapshot$root, imported$raw_file_id)
  testthat::expect_match(run_id, "^RPR[0-9]{6}$")
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  run <- DBI::dbGetQuery(conn, "SELECT status, is_current, parameter_json FROM raw_processing_runs WHERE processing_run_id = ?", params = list(run_id))
  testthat::expect_identical(run$status, "queued")
  testthat::expect_identical(run$is_current, 1L)
  testthat::expect_true(all(c("raw_file_compound_mappings", "detected_chrom_peaks", "ion_peak_candidate_matches", "source_ms2_spectra") %in% DBI::dbListTables(conn)))
})

testthat::test_that("real demo file produces versioned peaks, candidates and source MS2", {
  testthat::skip_if_not_installed("xcms")
  testthat::skip_if_not_installed("MsExperiment")
  source_file <- file.path(project_test_root, "demo", "database_construction", "POS", "Mix_A_NCE25.mzXML")
  testthat::skip_if_not(file.exists(source_file), "database construction demo is unavailable")

  snapshot <- raw_test_project("Real peak processing", ion_modes = "positive", runtime_min = 18)
  compound_id <- raw_test_compound(snapshot$root, "Pyrrole-3-carboxylic acid", "C5H5NO2", 111.032)
  save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+", stats::setNames(0.7, compound_id))
  imported <- import_raw_file(snapshot$root, source_file, inspect_metadata = TRUE)
  save_raw_file_mapping(snapshot$root, imported$raw_file_id, compound_id)
  run_id <- create_raw_processing_run(snapshot$root, imported$raw_file_id)
  result <- suppressWarnings(run_raw_file_processing(snapshot$root, run_id, actor = "test"))

  testthat::expect_gt(result$detected_peaks, 1000L)
  testthat::expect_gt(result$qualified_peaks, 1000L)
  testthat::expect_gte(result$candidates, 1L)
  testthat::expect_gte(result$candidates_with_ms2, 1L)
  workspace <- raw_processing_workspace(snapshot$root)
  testthat::expect_identical(workspace$files$run_status, "completed")
  testthat::expect_identical(
    names(workspace$candidates),
    c("raw_file_id", "compound_id", "preferred_name", "uploaded_name", "ion_target_count", "matched_peak_count", "ms2_count")
  )
  testthat::expect_equal(nrow(workspace$candidates), 1L)
  testthat::expect_identical(workspace$candidates$compound_id, compound_id)
  testthat::expect_equal(workspace$candidates$ion_target_count, 1L)
  testthat::expect_gte(workspace$candidates$matched_peak_count, 1L)
  testthat::expect_gte(workspace$candidates$ms2_count, 1L)
})

link_committed_compound_to_batch <- function(project_root, compound_id, batch_name) {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  existing <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT id, batch_id FROM import_batches",
      "WHERE project_fk = 1 AND batch_type = 'standards' AND name = ? AND deleted_at IS NULL"
    ),
    params = list(batch_name)
  )
  if (nrow(existing)) {
    batch_fk <- existing$id[[1L]]
    batch_id <- existing$batch_id[[1L]]
  } else {
    batch_id <- next_public_id(conn, "BATCH")
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO import_batches(batch_id, project_fk, batch_type, name, status, created_at, updated_at)",
        "VALUES (?, 1, 'standards', ?, 'committed', ?, ?)"
      ),
      params = list(batch_id, batch_name, now, now)
    )
    batch_fk <- DBI::dbGetQuery(
      conn, "SELECT id FROM import_batches WHERE batch_id = ?", params = list(batch_id)
    )$id[[1L]]
  }
  compound_fk <- DBI::dbGetQuery(
    conn, "SELECT id FROM compounds WHERE compound_id = ?", params = list(compound_id)
  )$id[[1L]]
  import_row_id <- next_public_id(conn, "IMPORT_ROW")
  row_number <- DBI::dbGetQuery(
    conn,
    "SELECT COALESCE(MAX(row_number), 0) + 1 AS n FROM standard_import_rows WHERE import_batch_fk = ?",
    params = list(batch_fk)
  )$n[[1L]]
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO standard_import_rows(",
      "import_row_id, import_batch_fk, row_number, name, raw_values_json, committed_compound_fk, created_at, updated_at",
      ") VALUES (?, ?, ?, ?, '{}', ?, ?, ?)"
    ),
    params = list(import_row_id, batch_fk, row_number, compound_id, compound_fk, now, now)
  )
  list(batch_id = batch_id, import_row_id = import_row_id)
}

testthat::test_that("sample mapping can filter approved compounds by compound import batch", {
  snapshot <- raw_test_project("Mapping batch filter", ion_modes = "positive", runtime_min = 18)
  mix_a <- raw_test_compound(snapshot$root, "Mix A compound", "C8H10N4O2", 194.080376)
  mix_b <- raw_test_compound(snapshot$root, "Mix B compound", "C5H5NO2", 111.032)
  batch_a <- link_committed_compound_to_batch(snapshot$root, mix_a, "Mix_A")
  batch_b <- link_committed_compound_to_batch(snapshot$root, mix_b, "Mix_B")
  source_file <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", source_file)
  imported <- import_raw_file(snapshot$root, source_file, "positive", sample_name = "QC-pos")

  listed <- list_compound_import_batches(snapshot$root)
  testthat::expect_setequal(listed$batch_id, c(batch_a$batch_id, batch_b$batch_id))
  testthat::expect_setequal(listed$name, c("Mix_A", "Mix_B"))

  all_compounds <- raw_mapping_compounds(snapshot$root, imported$raw_file_id)
  testthat::expect_setequal(all_compounds$compound_id, c(mix_a, mix_b))
  testthat::expect_true(all(c("import_batch_id", "import_batch_name") %in% names(all_compounds)))

  filtered <- raw_mapping_compounds(snapshot$root, imported$raw_file_id, compound_batch_id = batch_a$batch_id)
  testthat::expect_identical(filtered$compound_id, mix_a)
  testthat::expect_identical(filtered$import_batch_id, batch_a$batch_id)
  testthat::expect_identical(filtered$import_batch_name, "Mix_A")

  ui_html <- htmltools::renderTags(raw_files_workspace_ui(function(id) paste0("raw-", id), snapshot))$html
  testthat::expect_match(ui_html, "raw-mapping_compound_batch_id", fixed = TRUE)
  testthat::expect_match(ui_html, "Mix_A", fixed = TRUE)

  shiny::testServer(
    mod_raw_files_server,
    args = list(current_project = shiny::reactive(snapshot), refresh_project = function() NULL),
    {
      session$setInputs(file_table_rows_selected = 1L, mapping_compound_batch_id = batch_a$batch_id)
      session$flushReact()
      table_payload <- as.character(output$mapping_compound_table)
      testthat::expect_match(table_payload, mix_a, fixed = TRUE)
      testthat::expect_false(grepl(mix_b, table_payload, fixed = TRUE))
    }
  )
})

testthat::test_that("raw file overview can filter files by raw-file import batch", {
  snapshot <- create_project(new_test_parent(), "Overview batch filter", ion_modes = "positive")
  batch_a <- create_raw_file_import_batch(snapshot$root, "POS Mix_A")
  batch_b <- create_raw_file_import_batch(snapshot$root, "POS Mix_B")
  for (item in list(
    list(name = "A.mzML", sample = "Mix_A", batch = batch_a),
    list(name = "B.mzML", sample = "Mix_B", batch = batch_b)
  )) {
    source_file <- tempfile(fileext = ".mzML")
    writeLines(paste0("<mzML>", item$name, "</mzML>"), source_file)
    import_raw_file(
      snapshot$root, source_file, "positive",
      import_batch_id = item$batch, sample_name = item$sample
    )
  }

  all_files <- list_raw_files(snapshot$root)
  testthat::expect_identical(nrow(all_files), 2L)
  filtered <- list_raw_files(snapshot$root, import_batch_id = batch_a)
  testthat::expect_identical(nrow(filtered), 1L)
  testthat::expect_identical(filtered$sample_name, "Mix_A")
  testthat::expect_identical(filtered$batch_id, batch_a)
  workspace <- raw_file_workspace(snapshot$root, import_batch_id = batch_a)
  testthat::expect_identical(workspace$summary$raw_files, 1L)
  testthat::expect_identical(workspace$files$sample_name, "Mix_A")

  ui_html <- htmltools::renderTags(raw_files_workspace_ui(function(id) paste0("raw-", id), snapshot))$html
  testthat::expect_match(ui_html, "raw-overview_import_batch_id", fixed = TRUE)
  testthat::expect_match(ui_html, "POS Mix_A", fixed = TRUE)

  shiny::testServer(
    mod_raw_files_server,
    args = list(current_project = shiny::reactive(snapshot), refresh_project = function() NULL),
    {
      session$setInputs(overview_import_batch_id = batch_a)
      session$flushReact()
      table_payload <- as.character(output$file_table)
      testthat::expect_match(table_payload, "Mix_A", fixed = TRUE)
      testthat::expect_false(grepl("Mix_B", table_payload, fixed = TRUE))
    }
  )
})

testthat::test_that("peak parameters and one-shot processing live on step 4 after mapping", {
  snapshot <- create_project(new_test_parent(), "Upload peak params", ion_modes = "positive")
  ui_html <- htmltools::renderTags(raw_files_workspace_ui(function(id) paste0("raw-", id), snapshot))$html
  testthat::expect_match(ui_html, "4. Peak detection, matching, and EIC prep", fixed = TRUE)
  testthat::expect_match(ui_html, "start_full_processing", fixed = TRUE)
  testthat::expect_match(ui_html, "Detect peaks, match, and prepare EIC Review", fixed = TRUE)
  testthat::expect_false(grepl("peak detection starts by default after upload", ui_html, fixed = TRUE))
  testthat::expect_false(grepl("XCMS Peak Detection", ui_html, fixed = TRUE))
  upload_html <- sub("2\\. Raw File Overview.*", "", ui_html)
  testthat::expect_false(grepl("xcms_ppm", upload_html, fixed = TRUE))
  step4 <- sub(".*4\\. Peak detection, matching, and EIC prep", "", ui_html)
  testthat::expect_match(step4, "xcms_ppm", fixed = TRUE)
  testthat::expect_match(step4, "peakwidth_min", fixed = TRUE)
  testthat::expect_match(step4, "sn_threshold", fixed = TRUE)
  testthat::expect_match(step4, "min_apex_intensity", fixed = TRUE)
  testthat::expect_match(step4, "match_ppm", fixed = TRUE)
  testthat::expect_match(ui_html, "open_eic_review", fixed = TRUE)
  testthat::expect_match(step4, "raw-processing-toolbar", fixed = TRUE)
  toolbar_and_help <- sub("Candidate Match Summary.*", "", step4)
  testthat::expect_match(toolbar_and_help, "open_eic_review", fixed = TRUE)
  testthat::expect_match(ui_html, "Finish Sample Mapping", fixed = TRUE)
  testthat::expect_match(ui_html, "Checking files in Overview does not start peak detection", fixed = TRUE)
  testthat::expect_match(ui_html, "Preview matches are not saved until you apply matched rows", fixed = TRUE)
})

testthat::test_that("empty pending processing message points to Sample Mapping", {
  testthat::expect_match(
    raw_files_no_pending_processing_message(),
    "Sample Mapping",
    fixed = TRUE
  )
  testthat::expect_match(
    raw_files_no_pending_processing_message(),
    "Go to Sample Mapping",
    fixed = TRUE
  )
})

testthat::test_that("mapped raw files without a completed run are pending full processing", {
  snapshot <- raw_test_project("Pending processing", ion_modes = "positive", runtime_min = 18)
  compound_id <- raw_test_compound(snapshot$root, "Caffeine", "C8H10N4O2", 194.080376)
  save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+")
  source_file <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", source_file)
  imported <- import_raw_file(snapshot$root, source_file, "positive", sample_name = "QC-pos")
  testthat::expect_identical(raw_files_pending_processing(snapshot$root), character())
  save_raw_file_mapping(snapshot$root, imported$raw_file_id, compound_id)
  testthat::expect_identical(raw_files_pending_processing(snapshot$root), imported$raw_file_id)
  run_id <- create_raw_processing_run(snapshot$root, imported$raw_file_id)
  testthat::expect_identical(raw_files_pending_processing(snapshot$root), character())
  conn <- db_connect_project(snapshot$root)
  DBI::dbExecute(conn, "UPDATE raw_processing_runs SET status = 'failed' WHERE processing_run_id = ?", params = list(run_id))
  DBI::dbDisconnect(conn)
  testthat::expect_identical(raw_files_pending_processing(snapshot$root), imported$raw_file_id)
  queued <- start_mapped_raw_processing(snapshot$root, actor = "test")
  testthat::expect_length(queued, 1L)
  testthat::expect_identical(raw_files_pending_processing(snapshot$root), character())
})

testthat::test_that("mapping upload matches uploaded or confirmed name based on name_source", {
  snapshot <- raw_test_project("Mapping dual names", ion_modes = "positive", runtime_min = 18)
  compound_id <- raw_test_compound(snapshot$root, "Pyruvic oxime", "C3H5NO2", 87.032)
  conn <- db_connect_project(snapshot$root)
  DBI::dbExecute(
    conn, "UPDATE compounds SET uploaded_name = ? WHERE compound_id = ?",
    params = list("Pyruvatoxime", compound_id)
  )
  DBI::dbDisconnect(conn)
  save_ion_targets(snapshot$root, "positive", compound_id, "[M+H]+")
  source_file <- tempfile(fileext = ".mzML")
  writeLines("<mzML />", source_file)
  imported <- import_raw_file(snapshot$root, source_file, "positive", sample_name = "Mix_D_NCE25")

  mapping_for <- function(name) {
    data.frame(
      raw_file_id = imported$raw_file_id, raw_file_name = NA_character_, sample_name = NA_character_,
      ion_mode = "positive", compound_id = NA_character_, compound_name = name, stringsAsFactors = FALSE
    )
  }
  write_mapping <- function(name) {
    path <- tempfile(fileext = ".csv")
    utils::write.csv(mapping_for(name), path, row.names = FALSE, na = "")
    path
  }

  uploaded_hit <- read_raw_mapping_upload(snapshot$root, write_mapping("Pyruvatoxime"), "map.csv")
  uploaded_miss <- read_raw_mapping_upload(snapshot$root, write_mapping("Pyruvic oxime"), "map.csv")
  testthat::expect_identical(uploaded_hit$status, "matched")
  testthat::expect_identical(uploaded_hit$compound_id, compound_id)
  testthat::expect_identical(uploaded_miss$status, "not_found")

  preferred_hit <- read_raw_mapping_upload(
    snapshot$root, write_mapping("Pyruvic oxime"), "map.csv", name_source = "preferred_name"
  )
  preferred_miss <- read_raw_mapping_upload(
    snapshot$root, write_mapping("Pyruvatoxime"), "map.csv", name_source = "preferred_name"
  )
  testthat::expect_identical(preferred_hit$status, "matched")
  testthat::expect_identical(preferred_hit$compound_id, compound_id)
  testthat::expect_identical(preferred_miss$status, "not_found")

  applied <- apply_raw_mapping_upload(snapshot$root, uploaded_hit, actor = "test")
  testthat::expect_identical(applied, 1L)
  testthat::expect_identical(raw_mapping_compounds(snapshot$root, imported$raw_file_id)$mapped, 1L)
})

testthat::test_that("mapping upload UI lets the user choose uploaded or confirmed name", {
  source <- paste(readLines(file.path(project_test_root, "R", "mod_raw_files.R")), collapse = "\n")
  testthat::expect_match(source, 'ns("mapping_name_source")', fixed = TRUE)
  testthat::expect_match(source, "Uploaded name", fixed = TRUE)
  testthat::expect_match(source, "Confirmed name", fixed = TRUE)
  testthat::expect_match(source, "name_source = input$mapping_name_source", fixed = TRUE)
})

testthat::test_that("peak QC rejects by FWHM instead of integration window width", {
  params <- raw_processing_defaults()
  peaks <- cbind(
    rt = c(120, 120, 120, 120),
    rtmin = c(20, 20, 20, 20),
    rtmax = c(220, 220, 220, 220),
    maxo = c(1e6, 1e6, 1e6, 1e6),
    into = c(1.596e7, 1.88e8, 9.4e5, NA),
    sn = c(50, 50, 50, 50)
  )
  quality <- raw_peak_quality(peaks, params)
  fwhm <- 0.94 * peaks[, "into"] / peaks[, "maxo"]
  testthat::expect_equal(quality$width[c(1, 2, 3)], fwhm[c(1, 2, 3)])
  testthat::expect_equal(quality$width[[4]], unname(peaks[4, "rtmax"] - peaks[4, "rtmin"]))
  testthat::expect_identical(
    quality$status,
    c("qualified", "rejected_by_qc", "rejected_by_qc", "rejected_by_qc")
  )
})
