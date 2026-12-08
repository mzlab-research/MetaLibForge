commit_test_candidate <- function(preferred_name = "Caffeine", pubchem_cid = "2519",
                                  inchikey = "RYYVLZVUVIJVGH-UHFFFAOYSA-N",
                                  canonical_smiles = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
                                  molecular_formula = "C8H10N4O2",
                                  monoisotopic_mass = 194.080376, confidence = 0.98) {
  list(
    provider = "pubchem", source_identifier = pubchem_cid, preferred_name = preferred_name,
    synonym = preferred_name, synonyms_json = jsonlite::toJSON(preferred_name, auto_unbox = FALSE),
    cas_id = NA_character_, pubchem_cid = pubchem_cid, inchikey = inchikey,
    canonical_smiles = canonical_smiles, isomeric_smiles = canonical_smiles,
    inchi = NA_character_, molecular_formula = molecular_formula,
    monoisotopic_mass = monoisotopic_mass, molecular_weight = monoisotopic_mass,
    hmdb_id = NA_character_, kegg_id = NA_character_, chebi_id = NA_character_,
    lipidmaps_id = NA_character_, kingdom = "Organic compounds", superclass = NA_character_,
    class = NA_character_, subclass = NA_character_, direct_parent = NA_character_,
    match_evidence_json = jsonlite::toJSON(list(query = "commit test"), auto_unbox = TRUE),
    confidence = confidence, selected = 0L, cache_entry_fk = NA_integer_,
    alternative_parents_json = "[]", classification_status = "complete",
    classification_error = NA_character_, classyfire_cache_entry_fk = NA_integer_
  )
}

complete_commit_method <- function(project_root, ion_modes = c("positive", "negative")) {
  gradient <- data.frame(
    time_min = c(0, 10),
    mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95),
    flow_rate_ml_min = c(0.3, 0.3)
  )
  ms_methods <- stats::setNames(lapply(ion_modes, function(mode) {
    list(instrument_model = "Q Exactive", acquisition_type = "Full scan",
         ms1_min_mz = 70, ms1_max_mz = 1000)
  }), ion_modes)
  save_method_configuration(
    project_root,
    method = list(
      column_name = "BEH Amide", mobile_phase_a = "Water + 0.1% FA",
      mobile_phase_b = "Acetonitrile + 0.1% FA", runtime_min = 10
    ),
    ion_modes = ion_modes, gradient = gradient, ms_methods = ms_methods
  )
}

create_commit_batch <- function(snapshot, data, candidates = NULL, decisions = NULL) {
  source <- tempfile(fileext = ".csv")
  utils::write.csv(data, source, row.names = FALSE, na = "", quote = TRUE)
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "commit.csv")
  batch_id <- batch$batch$batch_id[[1L]]
  validated <- validate_standard_import_batch(snapshot$root, batch_id)
  testthat::expect_identical(validated$errors, 0L)

  conn <- db_connect_project(snapshot$root)
  batch_row <- db_get_standard_import_batch_record(conn, batch_id)
  rows <- db_get_standard_import_rows(conn, batch_row$id[[1L]])
  if (is.null(candidates)) {
    candidates <- lapply(seq_len(nrow(rows)), function(i) commit_test_candidate(
      preferred_name = rows$name[[i]], pubchem_cid = as.character(9000L + i),
      inchikey = paste0(sprintf("%014d", i), "-ABCDEFGHIJ-K"),
      canonical_smiles = paste0("C", paste(rep("C", i), collapse = "")),
      molecular_formula = paste0("C", i + 1L, "H", (i + 1L) * 2L + 2L),
      monoisotopic_mass = 50 + i
    ))
  }
  for (i in seq_len(nrow(rows))) {
    candidate <- candidates[[i]]
    inserted <- db_insert_compound_candidate(conn, rows$id[[i]], candidate, utc_now())
    db_select_compound_candidate(conn, rows$id[[i]], inserted$id, utc_now())
    db_insert_suggested_provenance(conn, batch_row$id[[1L]], rows$id[[i]], candidate, rows[i, , drop = FALSE], utc_now())
    db_finish_enrichment_row(
      conn, rows$id[[i]],
      list(
        enrichment_status = "complete", resolution_status = "resolved", query_type = "name",
        query_value = rows$name[[i]], provider = "pubchem", message = "Commit test fixture",
        classification_status = "complete", selected_candidate_fk = inserted$id,
        identity_confidence = candidate$confidence
      ),
      utc_now()
    )
  }
  db_finish_enrichment_batch(conn, batch_row$id[[1L]], utc_now())
  DBI::dbDisconnect(conn)

  review <- start_standard_review(snapshot$root, batch_id)
  if (!is.null(decisions)) {
    for (i in seq_along(decisions)) {
      set_standard_review_decision(
        snapshot$root, batch_id, review$rows$import_row_id[[i]], decisions[[i]],
        note = if (identical(decisions[[i]], "reject")) "test reject" else NULL
      )
    }
  }
  get_standard_review(snapshot$root, batch_id)
}

testthat::test_that("migration 007 adds persistent Commit fields", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Commit migration", ion_modes = "positive")
  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  testthat::expect_true(all(c(
    "commit_started_at", "committed_by", "commit_summary_json"
  ) %in% DBI::dbListFields(conn, "import_batches")))
  testthat::expect_true(all(c(
    "committed_compound_fk", "committed_standard_fk", "committed_solution_fk", "committed_at"
  ) %in% DBI::dbListFields(conn, "standard_import_rows")))
})

testthat::test_that("Commit preflight blocks unfinished review and incomplete first method", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Commit blockers", ion_modes = c("positive", "negative"))
  review <- create_commit_batch(snapshot, data.frame(name = "Caffeine"))
  batch_id <- review$batch$batch_id[[1L]]
  pending <- get_standard_commit(snapshot$root, batch_id)
  testthat::expect_false(pending$eligible)
  testthat::expect_true("review_not_terminal" %in% pending$issues$code)

  set_standard_review_decision(snapshot$root, batch_id, review$rows$import_row_id[[1L]], "add_new")
  incomplete <- get_standard_commit(snapshot$root, batch_id)
  testthat::expect_false(incomplete$eligible)
  testthat::expect_true(incomplete$requires_lock_confirmation)
  testthat::expect_true(all(c(
    "missing_column_name", "missing_mobile_phase_a", "missing_mobile_phase_b",
    "missing_runtime_min", "missing_positive_column_name", "missing_negative_column_name",
    "missing_positive_instrument_model",
    "missing_negative_instrument_model"
  ) %in% incomplete$issues$code))
  testthat::expect_false("gradient_too_short" %in% incomplete$issues$code)
})

testthat::test_that("first Commit does not require LC gradient points", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "No gradient", ion_modes = c("positive", "negative"))
  save_method_configuration(
    snapshot$root,
    method = list(
      column_name = "BEH Amide", mobile_phase_a = "Water + 0.1% FA",
      mobile_phase_b = "Acetonitrile + 0.1% FA", runtime_min = 10
    ),
    ion_modes = c("positive", "negative"),
    gradient = empty_gradient(),
    ms_methods = stats::setNames(lapply(c("positive", "negative"), function(mode) {
      list(instrument_model = "Q Exactive", acquisition_type = "Full scan",
           ms1_min_mz = 70, ms1_max_mz = 1000)
    }), c("positive", "negative"))
  )
  review <- create_commit_batch(snapshot, data.frame(name = "Caffeine"), decisions = "add_new")
  pending <- get_standard_commit(snapshot$root, review$batch$batch_id[[1L]])
  testthat::expect_false("gradient_too_short" %in% pending$issues$code)
  testthat::expect_true(pending$eligible)
})

testthat::test_that("first add_new Commit is atomic, auditable, recoverable and locks the method", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "First Commit", ion_modes = c("positive", "negative"))
  complete_commit_method(snapshot$root)
  data <- data.frame(
    name = "Caffeine", supplier = "Sigma", purity_value = "99.5",
    concentration_value = "1", concentration_unit = "mg/mL", solvent = "Methanol"
  )
  review <- create_commit_batch(snapshot, data, candidates = list(commit_test_candidate()), decisions = "add_new")
  batch_id <- review$batch$batch_id[[1L]]
  ready <- get_standard_commit(snapshot$root, batch_id)
  testthat::expect_true(ready$eligible)
  testthat::expect_true(ready$requires_lock_confirmation)
  testthat::expect_equal(ready$summary$new_compounds, 1)
  testthat::expect_equal(ready$summary$new_standards, 0)
  testthat::expect_equal(ready$summary$new_solutions, 0)
  testthat::expect_error(commit_standard_import_batch(snapshot$root, batch_id), "must confirm explicitly")

  committed <- commit_standard_import_batch(snapshot$root, batch_id, confirm_method_lock = TRUE, actor = "tester")
  testthat::expect_identical(committed$batch$status[[1L]], "committed")
  testthat::expect_identical(committed$project$project$method_locked[[1L]], 1L)
  testthat::expect_equal(committed$project$counts$compounds, 1)
  testthat::expect_equal(committed$project$counts$standards, 0)
  testthat::expect_equal(committed$project$counts$solutions, 0)
  testthat::expect_true(all(!is.na(committed$results$compound_id)))
  testthat::expect_true(all(!is.na(committed$results$committed_at)))
  testthat::expect_true(!"standard_id" %in% names(committed$results) || all(is.na(committed$results$standard_id)))
  testthat::expect_true(!"solution_id" %in% names(committed$results) || all(is.na(committed$results$solution_id)))

  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  compound <- DBI::dbGetQuery(
    conn,
    "SELECT supplier, purity_value, purity_unit, concentration_value, concentration_unit, solvent FROM compounds"
  )
  provenance <- DBI::dbGetQuery(
    conn,
    "SELECT entity_type, entity_public_id, field_name FROM field_provenance WHERE import_batch_fk = ? AND entity_public_id IS NOT NULL",
    params = list(committed$batch$id[[1L]])
  )
  audits <- DBI::dbGetQuery(
    conn,
    "SELECT event_type FROM audit_events WHERE event_type IN ('standard_import_row_committed', 'standards_batch_committed', 'method_locked')"
  )
  DBI::dbDisconnect(conn)
  testthat::expect_identical(compound$supplier[[1L]], "Sigma")
  testthat::expect_equal(compound$purity_value[[1L]], 99.5)
  testthat::expect_identical(compound$purity_unit[[1L]], "%")
  testthat::expect_equal(compound$concentration_value[[1L]], 1)
  testthat::expect_identical(compound$concentration_unit[[1L]], "mg/mL")
  testthat::expect_identical(compound$solvent[[1L]], "Methanol")
  testthat::expect_true("compound" %in% provenance$entity_type)
  testthat::expect_false(any(c("standard", "solution") %in% provenance$entity_type))
  testthat::expect_identical(unique(provenance$entity_type[provenance$field_name == "supplier"]), "compound")
  testthat::expect_true(all(c("standard_import_row_committed", "standards_batch_committed", "method_locked") %in% audits$event_type))

  reopened <- get_standard_commit(snapshot$root, batch_id)
  testthat::expect_identical(reopened$batch$status[[1L]], "committed")
  testthat::expect_identical(nrow(reopened$results), 1L)
  testthat::expect_error(
    commit_standard_import_batch(snapshot$root, batch_id, confirm_method_lock = TRUE),
    "already committed"
  )
})

testthat::test_that("Commit keeps the uploaded name and the confirmed Candidate name", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Uploaded name", ion_modes = "positive")
  complete_commit_method(snapshot$root, "positive")
  review <- create_commit_batch(
    snapshot,
    data.frame(name = "O-Hydroxyhippuric acid", molecular_formula = "C9H9NO4"),
    candidates = list(commit_test_candidate(
      preferred_name = "Salicyluric Acid",
      pubchem_cid = "10113",
      molecular_formula = "C9H9NO4",
      monoisotopic_mass = 195.053158
    )),
    decisions = "add_new"
  )
  committed <- commit_standard_import_batch(
    snapshot$root, review$batch$batch_id[[1L]], confirm_method_lock = TRUE, actor = "tester"
  )
  listed <- list_project_compounds(snapshot$root)
  testthat::expect_true("uploaded_name" %in% names(listed))
  testthat::expect_identical(listed$uploaded_name[[1L]], "O-Hydroxyhippuric acid")
  testthat::expect_identical(listed$preferred_name[[1L]], "Salicyluric Acid")
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  stored <- DBI::dbGetQuery(conn, "SELECT uploaded_name, preferred_name FROM compounds")
  testthat::expect_identical(stored$uploaded_name[[1L]], "O-Hydroxyhippuric acid")
  testthat::expect_identical(stored$preferred_name[[1L]], "Salicyluric Acid")
  testthat::expect_identical(committed$project$counts$compounds, 1)
})

testthat::test_that("conflicting metadata for one reused new Compound blocks Commit", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Commit metadata conflict", ion_modes = "positive")
  complete_commit_method(snapshot$root, "positive")
  data <- data.frame(
    name = c("Caffeine source A", "Caffeine source B"),
    supplier = c("Supplier A", "Supplier B")
  )
  candidate <- commit_test_candidate()
  review <- create_commit_batch(snapshot, data, candidates = list(candidate, candidate))
  first_id <- review$rows$import_row_id[[1L]]
  save_review_field_values(
    snapshot$root, review$batch$batch_id[[1L]], first_id,
    list(preferred_name = "Manually named caffeine")
  )
  for (id in review$rows$import_row_id) {
    set_standard_review_decision(snapshot$root, review$batch$batch_id[[1L]], id, "add_new")
  }
  preflight <- get_standard_commit(snapshot$root, review$batch$batch_id[[1L]])
  testthat::expect_false(preflight$eligible)
  testthat::expect_identical(sum(preflight$issues$code == "within_batch_compound_metadata_conflict"), 2L)
})

testthat::test_that("complementary metadata is merged when new Standards reuse one Compound", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Commit metadata merge", ion_modes = "positive")
  complete_commit_method(snapshot$root, "positive")
  data <- data.frame(
    name = c("Caffeine source A", "Caffeine source B"),
    supplier = c("Supplier A", "Supplier B")
  )
  first <- commit_test_candidate()
  first$class <- NA_character_
  second <- commit_test_candidate()
  second$class <- "Methylxanthines"
  review <- create_commit_batch(snapshot, data, candidates = list(first, second), decisions = c("add_new", "add_new"))
  result <- commit_standard_import_batch(
    snapshot$root, review$batch$batch_id[[1L]], confirm_method_lock = TRUE
  )
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  compound <- DBI::dbGetQuery(conn, "SELECT class FROM compounds WHERE compound_id = ?", params = list(result$results$compound_id[[1L]]))
  DBI::dbDisconnect(conn)
  testthat::expect_identical(compound$class[[1L]], "Methylxanthines")
})

testthat::test_that("skip and reject Commit no formal entities and do not lock the method", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Commit no writes", ion_modes = "positive")
  data <- data.frame(name = c("Skip me", "Reject me"))
  candidates <- list(
    commit_test_candidate("Skip me", "8001", "AAAAAAAAAAAAAA-BBBBBBBBBB-C", "CC", "C2H6", 30),
    commit_test_candidate("Reject me", "8002", "CCCCCCCCCCCCCC-DDDDDDDDDD-E", "CCC", "C3H8", 44)
  )
  review <- create_commit_batch(snapshot, data, candidates = candidates, decisions = c("skip", "reject"))
  result <- commit_standard_import_batch(snapshot$root, review$batch$batch_id[[1L]])
  testthat::expect_equal(result$project$counts$compounds, 0)
  testthat::expect_equal(result$project$counts$standards, 0)
  testthat::expect_identical(result$project$project$method_locked[[1L]], 0L)
  testthat::expect_true(all(is.na(result$results$compound_id)))
  testthat::expect_true(all(!is.na(result$results$committed_at)))
})

testthat::test_that("an already locked project does not request first-lock confirmation again", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Commit already locked", ion_modes = "positive")
  commit_standard_record(snapshot$root, "Initial Compound")
  candidate <- commit_test_candidate(
    "New Compound", "6100", "EEEEEEEEEEEEEE-FFFFFFFFFF-G", "CCCC", "C4H10", 58
  )
  review <- create_commit_batch(
    project_snapshot(snapshot$root), data.frame(name = "New Compound"),
    candidates = list(candidate), decisions = "add_new"
  )
  preflight <- get_standard_commit(snapshot$root, review$batch$batch_id[[1L]])
  testthat::expect_true(preflight$method_locked)
  testthat::expect_false(preflight$requires_lock_confirmation)
  testthat::expect_true(preflight$eligible)
  result <- commit_standard_import_batch(snapshot$root, review$batch$batch_id[[1L]])
  testthat::expect_equal(result$transaction_summary$new_compounds, 1)
  testthat::expect_equal(result$transaction_summary$new_standards, 0)
})

testthat::test_that("a database error rolls back all formal writes, audit and ID sequences", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Commit rollback", ion_modes = "positive")
  complete_commit_method(snapshot$root, "positive")
  data <- data.frame(name = c("Compound A", "Compound B"), purity_value = c("99", "98"))
  candidates <- list(
    commit_test_candidate("Compound A", "7001", "AAAAAAAAAAAAAA-BBBBBBBBBB-C", "CC", "C2H6", 30),
    commit_test_candidate("Compound B", "7002", "CCCCCCCCCCCCCC-DDDDDDDDDD-E", "CCC", "C3H8", 44)
  )
  review <- create_commit_batch(snapshot, data, candidates = candidates, decisions = c("add_new", "add_new"))
  batch_id <- review$batch$batch_id[[1L]]
  conn <- db_connect_project(snapshot$root)
  before_sequences <- DBI::dbGetQuery(conn, "SELECT entity_type, next_value FROM id_sequences WHERE entity_type = 'COMPOUND'")
  second_row <- review$rows$import_row_id[[2L]]
  DBI::dbExecute(conn, "UPDATE standard_import_rows SET purity_value = '101' WHERE import_row_id = ?", params = list(second_row))
  DBI::dbDisconnect(conn)

  testthat::expect_error(
    commit_standard_import_batch(snapshot$root, batch_id, confirm_method_lock = TRUE),
    "CHECK constraint failed"
  )
  after <- project_snapshot(snapshot$root)
  testthat::expect_equal(after$counts$compounds, 0)
  testthat::expect_equal(after$counts$standards, 0)
  testthat::expect_identical(after$project$method_locked[[1L]], 0L)
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  after_sequences <- DBI::dbGetQuery(conn, "SELECT entity_type, next_value FROM id_sequences WHERE entity_type = 'COMPOUND'")
  batch <- db_commit_batch(conn, batch_id)
  commit_audits <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM audit_events WHERE event_type LIKE '%committed%'")$n[[1L]]
  DBI::dbDisconnect(conn)
  testthat::expect_identical(after_sequences, before_sequences)
  testthat::expect_identical(batch$status[[1L]], "review")
  testthat::expect_true(is.na(batch$commit_started_at[[1L]]))
  testthat::expect_identical(commit_audits, 0L)
})

testthat::test_that("Commit UI exposes preflight, lock warning and formal action", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Commit UI", ion_modes = "positive")
  complete_commit_method(snapshot$root, "positive")
  review <- create_commit_batch(snapshot, data.frame(name = "Caffeine"), candidates = list(commit_test_candidate()), decisions = "add_new")
  callback_called <- shiny::reactiveVal(FALSE)
  suppressWarnings(shiny::testServer(
    mod_standards_commit_server,
    args = list(
      current_project = shiny::reactive(snapshot),
      current_batch_id = shiny::reactive(review$batch$batch_id[[1L]]),
      on_committed = function(result) callback_called(TRUE)
    ),
    {
      html <- paste(as.character(output$workspace), collapse = "\n")
      testthat::expect_match(html, "Pre-check passed", fixed = TRUE)
      testthat::expect_match(html, "The first commit will permanently lock", fixed = TRUE)
      testthat::expect_match(html, "Commit batch", fixed = TRUE)
      testthat::expect_match(html, "No blocking issues or warnings found", fixed = TRUE)
      testthat::expect_false(grepl("commit_issues_dt", html, fixed = TRUE))
      session$setInputs(open_commit_confirmation = 1L)
      session$setInputs(confirm_method_lock = TRUE, confirm_commit = 1L)
      session$flushReact()
      testthat::expect_true(callback_called())
      committed_html <- paste(as.character(output$workspace), collapse = "\n")
      testthat::expect_match(committed_html, "This batch is already committed", fixed = TRUE)
      testthat::expect_match(committed_html, "commit_results_dt", fixed = TRUE)
    }
  ))
})

testthat::test_that("commit stores exact mass, metabolite type and imported reference RT", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Commit upload extensions", ion_modes = c("positive", "negative"))
  complete_commit_method(snapshot$root)
  data <- data.frame(
    name = "Caffeine",
    metabolite_type = "reference standards",
    exact_mass = "194.080376",
    reference_rt_min = "6.12",
    stringsAsFactors = FALSE
  )
  review <- create_commit_batch(snapshot, data, candidates = list(commit_test_candidate()), decisions = "add_new")
  committed <- commit_standard_import_batch(snapshot$root, review$batch$batch_id[[1L]], confirm_method_lock = TRUE)
  testthat::expect_equal(committed$project$counts$compounds, 1)
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  compound <- DBI::dbGetQuery(conn, "SELECT compound_id, metabolite_type, monoisotopic_mass FROM compounds")
  testthat::expect_identical(compound$metabolite_type[[1L]], "reference standards")
  rts <- DBI::dbGetQuery(
    conn,
    "SELECT ion_mode, reference_rt_min, source_type FROM reference_retention_times WHERE deleted_at IS NULL ORDER BY ion_mode"
  )
  testthat::expect_setequal(rts$ion_mode, c("positive", "negative"))
  testthat::expect_equal(rts$reference_rt_min, c(6.12, 6.12))
  testthat::expect_true(all(rts$source_type == "imported"))
})

testthat::test_that("existing reference standards attach imported RT without a new compound", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Commit existing reference", ion_modes = "positive")
  complete_commit_method(snapshot$root, "positive")
  existing <- commit_standard_record(snapshot$root, "Caffeine")
  data <- data.frame(
    name = "Caffeine",
    metabolite_type = "reference standards",
    reference_rt_min = "6.12",
    stringsAsFactors = FALSE
  )
  review <- create_commit_batch(
    project_snapshot(snapshot$root), data,
    candidates = list(commit_test_candidate()), decisions = "add_new"
  )
  committed <- commit_standard_import_batch(snapshot$root, review$batch$batch_id[[1L]])
  testthat::expect_equal(committed$project$counts$compounds, 1)
  testthat::expect_identical(committed$results$compound_id[[1L]], existing$compound_id)
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  rts <- DBI::dbGetQuery(conn, "SELECT reference_rt_min, source_type FROM reference_retention_times WHERE deleted_at IS NULL")
  testthat::expect_equal(rts$reference_rt_min[[1L]], 6.12)
  testthat::expect_identical(rts$source_type[[1L]], "imported")
})
