review_test_candidate <- function(preferred_name = "Caffeine", pubchem_cid = "2519",
                                  inchikey = "RYYVLZVUVIJVGH-UHFFFAOYSA-N",
                                  canonical_smiles = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
                                  molecular_formula = "C8H10N4O2", confidence = 0.98) {
  list(
    provider = "pubchem", source_identifier = pubchem_cid, preferred_name = preferred_name,
    synonym = preferred_name, synonyms_json = jsonlite::toJSON(preferred_name, auto_unbox = FALSE),
    cas_id = NA_character_, pubchem_cid = pubchem_cid, inchikey = inchikey,
    canonical_smiles = canonical_smiles, isomeric_smiles = canonical_smiles,
    inchi = NA_character_, molecular_formula = molecular_formula,
    monoisotopic_mass = 194.080376, molecular_weight = 194.19,
    hmdb_id = NA_character_, kegg_id = NA_character_, chebi_id = NA_character_,
    lipidmaps_id = NA_character_, kingdom = NA_character_, superclass = NA_character_,
    class = NA_character_, subclass = NA_character_, direct_parent = NA_character_,
    match_evidence_json = jsonlite::toJSON(list(query = "test"), auto_unbox = TRUE),
    confidence = confidence, selected = 0L, cache_entry_fk = NA_integer_,
    alternative_parents_json = "[]", classification_status = "pending",
    classification_error = NA_character_, classyfire_cache_entry_fk = NA_integer_
  )
}

new_review_setup <- function(data = data.frame(name = "Caffeine"),
                             candidates = list(review_test_candidate()), selected_index = 1L) {
  parent <- new_test_parent()
  snapshot <- create_project(parent, paste("Review", sample.int(1000000L, 1L)), ion_modes = c("positive", "negative"))
  source <- tempfile(fileext = ".csv")
  utils::write.csv(data, source, row.names = FALSE, na = "", quote = TRUE)
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "review.csv")
  batch_id <- batch$batch$batch_id[[1L]]
  validated <- validate_standard_import_batch(snapshot$root, batch_id)
  testthat::expect_identical(validated$errors, 0L)

  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch_row <- db_get_standard_import_batch_record(conn, batch_id)
  import_row <- db_get_standard_import_rows(conn, batch_row$id[[1L]])[1L, , drop = FALSE]
  inserted <- lapply(candidates, function(candidate) {
    db_insert_compound_candidate(conn, import_row$id[[1L]], candidate, utc_now())
  })
  selected_fk <- NA_integer_
  if (!is.null(selected_index)) {
    selected_fk <- inserted[[selected_index]]$id
    db_select_compound_candidate(conn, import_row$id[[1L]], selected_fk, utc_now())
  }
  db_finish_enrichment_row(
    conn, import_row$id[[1L]],
    list(
      enrichment_status = "complete",
      resolution_status = if (is.null(selected_index)) "ambiguous" else "resolved",
      query_type = "name", query_value = import_row$name[[1L]], provider = "pubchem",
      message = "Review test fixture", classification_status = "pending",
      selected_candidate_fk = selected_fk,
      identity_confidence = if (is.null(selected_index)) 0.50 else candidates[[selected_index]]$confidence
    ),
    utc_now()
  )
  db_finish_enrichment_batch(conn, batch_row$id[[1L]], utc_now())
  list(
    snapshot = snapshot, batch_id = batch_id, import_row_id = import_row$import_row_id[[1L]],
    candidate_ids = vapply(inserted, `[[`, character(1L), "candidate_id")
  )
}

insert_review_compound <- function(project_root, preferred_name = "Caffeine",
                                   pubchem_cid = "2519",
                                   inchikey = "RYYVLZVUVIJVGH-UHFFFAOYSA-N",
                                   canonical_smiles = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
                                   molecular_formula = "PROJECT-FORMULA") {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  compound_id <- next_public_id(conn, "COMPOUND")
  now <- utc_now()
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO compounds(compound_id, project_fk, preferred_name, pubchem_cid, inchikey,",
      "canonical_smiles, molecular_formula, review_status, created_at, updated_at)",
      "VALUES (?, 1, ?, ?, ?, ?, ?, 'approved', ?, ?)"
    ),
    params = list(
      compound_id, preferred_name, db_text(pubchem_cid), db_text(inchikey),
      db_text(canonical_smiles), db_text(molecular_formula), now, now
    )
  )
  compound_id
}

testthat::test_that("migration 006 creates persistent review state", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Review migration", ion_modes = "positive")
  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  testthat::expect_true("review_field_values" %in% DBI::dbListTables(conn))
  testthat::expect_true(all(c("review_started_at", "reviewed_at") %in% DBI::dbListFields(conn, "import_batches")))
  testthat::expect_true(all(c("review_note", "reviewed_by", "reviewed_at") %in% DBI::dbListFields(conn, "standard_import_rows")))
  testthat::expect_true(all(c("selected_by", "selected_at", "selection_note") %in% DBI::dbListFields(conn, "compound_candidates")))
})

testthat::test_that("Review remains staging-only and does not lock the method", {
  setup <- new_review_setup()
  start_standard_review(setup$snapshot$root, setup$batch_id)
  set_standard_review_decision(setup$snapshot$root, setup$batch_id, setup$import_row_id, "add_new")
  reopened <- open_project(setup$snapshot$root)
  testthat::expect_identical(reopened$counts$compounds, 0)
  testthat::expect_identical(reopened$counts$standards, 0)
  testthat::expect_identical(reopened$project$method_locked[[1L]], 0L)
  testthat::expect_no_error(save_method_configuration(
    setup$snapshot$root, list(column_name = "Still editable after Review"), c("positive", "negative")
  ))
})

testthat::test_that("multiple candidates require and persist an explicit selection", {
  second <- review_test_candidate(
    "Alternative caffeine", "222", "AAAAAAAAAAAAAA-BBBBBBBBBB-C", "CN", "CH5N", 0.55
  )
  setup <- new_review_setup(candidates = list(review_test_candidate(confidence = 0.60), second), selected_index = NULL)
  started <- start_standard_review(setup$snapshot$root, setup$batch_id)
  testthat::expect_true(is.na(started$rows$candidate_id[[1L]]))
  selected <- select_standard_candidate(
    setup$snapshot$root, setup$batch_id, setup$import_row_id, setup$candidate_ids[[2L]],
    note = "selected after manual review"
  )
  testthat::expect_identical(selected$selected_row$selected_candidate_fk[[1L]], selected$candidates$id[selected$candidates$candidate_id == setup$candidate_ids[[2L]]][[1L]])
  reopened <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  testthat::expect_identical(reopened$candidates$candidate_id[reopened$candidates$selected == 1L][[1L]], setup$candidate_ids[[2L]])
  testthat::expect_identical(reopened$candidates$selected_by[reopened$candidates$selected == 1L][[1L]], "user")
  testthat::expect_identical(
    review_stage_label(
      reopened$selected_row$review_status[[1L]], setup$candidate_ids[[2L]],
      reopened$selected_row$final_action[[1L]], reopened$selected_row$resolution_status[[1L]]
    ),
    "Identity confirmed, waiting for a final decision"
  )
})

testthat::test_that("candidate and field identity changes invalidate terminal decisions", {
  second <- review_test_candidate(
    "Alternative caffeine", "222", "AAAAAAAAAAAAAA-BBBBBBBBBB-C", "CN", "CH5N", 0.75
  )
  setup <- new_review_setup(candidates = list(review_test_candidate(), second), selected_index = 1L)
  start_standard_review(setup$snapshot$root, setup$batch_id)
  set_standard_review_decision(setup$snapshot$root, setup$batch_id, setup$import_row_id, "add_new")
  selected <- select_standard_candidate(setup$snapshot$root, setup$batch_id, setup$import_row_id, setup$candidate_ids[[2L]])
  testthat::expect_true(is.na(selected$selected_row$final_action[[1L]]))
  testthat::expect_identical(selected$selected_row$review_status[[1L]], "needs_review")

  set_standard_review_decision(setup$snapshot$root, setup$batch_id, setup$import_row_id, "add_new")
  edited <- save_review_field_values(
    setup$snapshot$root, setup$batch_id, setup$import_row_id,
    list(preferred_name = "Manually reviewed alternative")
  )
  testthat::expect_true(is.na(edited$selected_row$final_action[[1L]]))
  provenance <- edited$fields[edited$fields$field_name == "preferred_name", , drop = FALSE]
  testthat::expect_identical(provenance$final_source[[1L]], "manual")
})

testthat::test_that("duplicate evidence counts unique entities and exact matches block Add new", {
  setup <- new_review_setup()
  compound_id <- insert_review_compound(setup$snapshot$root)
  review <- start_standard_review(setup$snapshot$root, setup$batch_id)
  row <- review$rows[review$rows$import_row_id == setup$import_row_id, , drop = FALSE]
  testthat::expect_identical(row$duplicate_count[[1L]], 1L)
  detail <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  testthat::expect_true(all(c("exact_structure", "same_pubchem", "same_normalized_structure") %in% detail$duplicates$match_type))
  testthat::expect_true(all(detail$duplicates$matched_entity_public_id == compound_id))
  testthat::expect_error(
    set_standard_review_decision(setup$snapshot$root, setup$batch_id, setup$import_row_id, "add_new"),
    "Strong Compound duplicate evidence"
  )
})

testthat::test_that("same InChIKey connectivity is review-only and does not auto-link", {
  setup <- new_review_setup(candidates = list(review_test_candidate(
    inchikey = "AAAAAAAAAAAAAA-UHFFFAOYSA-N", pubchem_cid = "101", canonical_smiles = "CC"
  )))
  compound_id <- insert_review_compound(
    setup$snapshot$root, pubchem_cid = "202", inchikey = "AAAAAAAAAAAAAA-BBBBBBBBBB-C",
    canonical_smiles = "CCC"
  )
  start_standard_review(setup$snapshot$root, setup$batch_id)
  detail <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  testthat::expect_true("same_connectivity" %in% detail$duplicates$match_type)
  testthat::expect_true(is.na(detail$selected_row$matched_compound_fk[[1L]]))
  testthat::expect_identical(recommended_standard_review_action(detail)$action, "add_new")
  explicit <- recommended_standard_review_action(detail, compound_target = compound_id)
  testthat::expect_identical(explicit$action, "add_new")
  testthat::expect_null(explicit$target_id)
  testthat::expect_false(identical(explicit$action, "link_new_standard"))
  testthat::expect_false(identical(explicit$action, "update_existing_standard"))
  testthat::expect_no_error(
    set_standard_review_decision(setup$snapshot$root, setup$batch_id, setup$import_row_id, "add_new")
  )
})

testthat::test_that("matching an existing Compound by InChIKey still blocks add_new", {
  setup <- new_review_setup(data = data.frame(name = "Caffeine alias"))
  compound_id <- insert_review_compound(
    setup$snapshot$root,
    preferred_name = "Stored caffeine",
    pubchem_cid = "999001",
    inchikey = "RYYVLZVUVIJVGH-UHFFFAOYSA-N",
    canonical_smiles = "C"
  )
  start_standard_review(setup$snapshot$root, setup$batch_id)
  detail <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  inchikey_hits <- detail$duplicates[
    detail$duplicates$matched_entity_public_id == compound_id &
      detail$duplicates$match_type == "exact_structure",
    , drop = FALSE
  ]
  testthat::expect_identical(nrow(inchikey_hits), 1L)
  testthat::expect_false("same_pubchem" %in% detail$duplicates$match_type)
  testthat::expect_false("same_normalized_structure" %in% detail$duplicates$match_type)
  recommendation <- recommended_standard_review_action(detail)
  testthat::expect_null(recommendation$action)
  testthat::expect_false(identical(recommendation$action, "add_new"))
  testthat::expect_false(identical(recommendation$action, "link_new_standard"))
  testthat::expect_false(identical(recommendation$action, "update_existing_standard"))
  testthat::expect_error(
    set_standard_review_decision(setup$snapshot$root, setup$batch_id, setup$import_row_id, "add_new"),
    "Strong Compound duplicate evidence"
  )
})

testthat::test_that("link and update are not review decisions", {
  setup <- new_review_setup()
  start_standard_review(setup$snapshot$root, setup$batch_id)
  testthat::expect_error(
    set_standard_review_decision(setup$snapshot$root, setup$batch_id, setup$import_row_id, "link_new_standard"),
    "Invalid review decision"
  )
  testthat::expect_error(
    set_standard_review_decision(setup$snapshot$root, setup$batch_id, setup$import_row_id, "update_existing_standard"),
    "Invalid review decision"
  )
})

testthat::test_that("ordinary duplicate refresh preserves a still-matched compound target without linking", {
  setup <- new_review_setup()
  compound_id <- insert_review_compound(setup$snapshot$root)
  start_standard_review(setup$snapshot$root, setup$batch_id)
  set_review_duplicate_target(setup$snapshot$root, setup$batch_id, setup$import_row_id, "compound", compound_id)
  refreshed <- start_standard_review(setup$snapshot$root, setup$batch_id)
  row <- refreshed$rows[refreshed$rows$import_row_id == setup$import_row_id, , drop = FALSE]
  testthat::expect_identical(row$matched_compound_id[[1L]], compound_id)
  testthat::expect_true(is.na(row$final_action[[1L]]))
  detail <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  recommendation <- recommended_standard_review_action(detail)
  testthat::expect_null(recommendation$action)
  testthat::expect_false(identical(recommendation$action, "link_new_standard"))
  testthat::expect_false(identical(recommendation$action, "update_existing_standard"))
  testthat::expect_false(identical(recommendation$action, "add_new"))
})

testthat::test_that("duplicate refresh clears a target that is no longer matched", {
  setup <- new_review_setup()
  compound_id <- insert_review_compound(setup$snapshot$root)
  start_standard_review(setup$snapshot$root, setup$batch_id)
  set_review_duplicate_target(setup$snapshot$root, setup$batch_id, setup$import_row_id, "compound", compound_id)

  conn <- db_connect_project(setup$snapshot$root)
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE compounds SET preferred_name = 'Unrelated project compound', pubchem_cid = '999999',",
      "inchikey = 'ZZZZZZZZZZZZZZ-UHFFFAOYSA-N', canonical_smiles = 'CCCC', updated_at = ?",
      "WHERE compound_id = ?"
    ),
    params = list(utc_now(), compound_id)
  )
  DBI::dbDisconnect(conn)

  refreshed <- start_standard_review(setup$snapshot$root, setup$batch_id)
  row <- refreshed$rows[refreshed$rows$import_row_id == setup$import_row_id, , drop = FALSE]
  testthat::expect_true(is.na(row$matched_compound_id[[1L]]))
  testthat::expect_true(is.na(row$final_action[[1L]]))
  testthat::expect_identical(row$review_status[[1L]], "needs_review")
})

testthat::test_that("candidate selection auto-adopts identity fields while advanced overrides preserve provenance", {
  data <- data.frame(name = "Caffeine", molecular_formula = "INPUT-FORMULA")
  setup <- new_review_setup(data = data)
  compound_id <- insert_review_compound(setup$snapshot$root, molecular_formula = "PROJECT-FORMULA")
  start_standard_review(setup$snapshot$root, setup$batch_id)
  detail <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  formula <- detail$fields[detail$fields$field_name == "molecular_formula", , drop = FALSE]
  testthat::expect_identical(formula$final_value[[1L]], "C8H10N4O2")
  testthat::expect_identical(formula$final_source[[1L]], "pubchem")
  testthat::expect_identical(formula$existing_record_id[[1L]], compound_id)
  testthat::expect_identical(formula$existing_record_status[[1L]], "suggested")

  input_value <- select_review_field_source(
    setup$snapshot$root, setup$batch_id, setup$import_row_id, "molecular_formula", "input"
  )
  formula <- input_value$fields[input_value$fields$field_name == "molecular_formula", , drop = FALSE]
  testthat::expect_identical(formula$final_value[[1L]], "INPUT-FORMULA")
  testthat::expect_identical(formula$final_source[[1L]], "input")

  project_value <- select_review_field_source(
    setup$snapshot$root, setup$batch_id, setup$import_row_id, "molecular_formula", "project"
  )
  formula <- project_value$fields[project_value$fields$field_name == "molecular_formula", , drop = FALSE]
  testthat::expect_identical(formula$final_value[[1L]], "PROJECT-FORMULA")
  testthat::expect_identical(formula$final_source[[1L]], "project")
})

testthat::test_that("recommended approval adds a new compound and does not auto-pick duplicates", {
  new_setup <- new_review_setup()
  start_standard_review(new_setup$snapshot$root, new_setup$batch_id)
  new_detail <- get_standard_review(new_setup$snapshot$root, new_setup$batch_id, new_setup$import_row_id)
  testthat::expect_identical(recommended_standard_review_action(new_detail)$action, "add_new")
  approved_new <- approve_recommended_standard_review(
    new_setup$snapshot$root, new_setup$batch_id, new_setup$import_row_id
  )
  testthat::expect_identical(approved_new$review$selected_row$final_action[[1L]], "add_new")

  duplicate_setup <- new_review_setup(data = data.frame(name = "Caffeine import"))
  insert_review_compound(duplicate_setup$snapshot$root, preferred_name = "Caffeine")
  start_standard_review(duplicate_setup$snapshot$root, duplicate_setup$batch_id)
  duplicate_detail <- get_standard_review(
    duplicate_setup$snapshot$root, duplicate_setup$batch_id, duplicate_setup$import_row_id
  )
  recommendation <- recommended_standard_review_action(duplicate_detail)
  testthat::expect_null(recommendation$action)
  testthat::expect_false(identical(recommendation$action, "link_new_standard"))
  testthat::expect_false(identical(recommendation$action, "update_existing_standard"))
  testthat::expect_false(identical(recommendation$action, "add_new"))
  testthat::expect_error(
    approve_recommended_standard_review(
      duplicate_setup$snapshot$root, duplicate_setup$batch_id, duplicate_setup$import_row_id
    ),
    "block auto-approval"
  )
})

testthat::test_that("skip and reject are terminal and reject requires a note", {
  skipped_setup <- new_review_setup()
  start_standard_review(skipped_setup$snapshot$root, skipped_setup$batch_id)
  skipped <- set_standard_review_decision(
    skipped_setup$snapshot$root, skipped_setup$batch_id, skipped_setup$import_row_id, "skip"
  )
  testthat::expect_identical(skipped$selected_row$review_status[[1L]], "approved")
  testthat::expect_identical(skipped$selected_row$final_action[[1L]], "skip")

  rejected_setup <- new_review_setup()
  start_standard_review(rejected_setup$snapshot$root, rejected_setup$batch_id)
  testthat::expect_error(
    set_standard_review_decision(rejected_setup$snapshot$root, rejected_setup$batch_id, rejected_setup$import_row_id, "reject"),
    "A reason is required"
  )
  rejected <- set_standard_review_decision(
    rejected_setup$snapshot$root, rejected_setup$batch_id, rejected_setup$import_row_id,
    "reject", note = "chemical identity could not be confirmed"
  )
  testthat::expect_identical(rejected$selected_row$review_status[[1L]], "rejected")
})

testthat::test_that("bulk acceptance handles only high-confidence unique records", {
  setup <- new_review_setup()
  start_standard_review(setup$snapshot$root, setup$batch_id)
  accepted <- bulk_accept_high_confidence_review(setup$snapshot$root, setup$batch_id)
  testthat::expect_identical(accepted$accepted, 1L)
  row <- accepted$review$rows[accepted$review$rows$import_row_id == setup$import_row_id, , drop = FALSE]
  testthat::expect_identical(row$final_action[[1L]], "add_new")
  testthat::expect_identical(row$review_status[[1L]], "approved")
})

testthat::test_that("bulk acceptance includes unique candidates at the enrichment confidence threshold", {
  setup <- new_review_setup(candidates = list(review_test_candidate(confidence = 0.80)))
  start_standard_review(setup$snapshot$root, setup$batch_id)
  accepted <- bulk_accept_high_confidence_review(setup$snapshot$root, setup$batch_id)
  testthat::expect_identical(accepted$accepted, 1L)
  testthat::expect_identical(accepted$review$summary$ready, 1L)
})

testthat::test_that("bulk acceptance excludes a unique name result that conflicts with the uploaded formula", {
  setup <- new_review_setup(
    data = data.frame(name = "Name-only collision", molecular_formula = "C10H14N2O6"),
    candidates = list(review_test_candidate(molecular_formula = "C8H6N2O", confidence = 0.80))
  )
  start_standard_review(setup$snapshot$root, setup$batch_id)
  accepted <- bulk_accept_high_confidence_review(setup$snapshot$root, setup$batch_id)
  testthat::expect_identical(accepted$accepted, 0L)
  testthat::expect_identical(accepted$review$summary$auto_resolved, 0L)
})

testthat::test_that("bulk acceptance includes a unique Candidate whose name is an alias of the upload", {
  setup <- new_review_setup(
    data = data.frame(name = "O-Hydroxyhippuric acid", molecular_formula = "C9H9NO4"),
    candidates = list(review_test_candidate(
      preferred_name = "Salicyluric Acid",
      pubchem_cid = "10113",
      molecular_formula = "C9H9NO4",
      confidence = 0.80
    ))
  )
  start_standard_review(setup$snapshot$root, setup$batch_id)
  review <- get_standard_review(setup$snapshot$root, setup$batch_id)
  row <- review$rows[review$rows$import_row_id == setup$import_row_id, , drop = FALSE]
  testthat::expect_false(review_identity_name_consistent(row$input_name, row$resolved_name))
  testthat::expect_true(review_bulk_acceptance_ready(row))
  accepted <- bulk_accept_high_confidence_review(setup$snapshot$root, setup$batch_id)
  testthat::expect_identical(accepted$accepted, 1L)
  testthat::expect_identical(accepted$review$summary$ready, 1L)
})

not_found_review_setup <- function() {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Not found bulk", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(name = "Mass only", exact_mass = "194.080376"), source, row.names = FALSE, na = "", quote = TRUE)
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "mass.csv")
  batch_id <- batch$batch$batch_id[[1L]]
  validated <- validate_standard_import_batch(snapshot$root, batch_id)
  testthat::expect_identical(validated$errors, 0L)
  conn <- db_connect_project(snapshot$root)
  rows <- db_get_standard_import_rows(conn, batch$batch$id[[1L]])
  db_finish_enrichment_row(
    conn, rows$id[[1L]],
    list(
      enrichment_status = "complete", resolution_status = "not_found", query_type = "name",
      query_value = "Mass only", provider = NA_character_, message = "No hit",
      classification_status = "not_available", selected_candidate_fk = NA_integer_,
      identity_confidence = NA_real_
    ),
    utc_now()
  )
  db_finish_enrichment_batch(conn, batch$batch$id[[1L]], utc_now())
  DBI::dbDisconnect(conn)
  list(snapshot = snapshot, batch_id = batch_id, import_row_id = rows$import_row_id[[1L]])
}

testthat::test_that("bulk acceptance includes unique manual-only upload-value rows", {
  setup <- not_found_review_setup()
  start_standard_review(setup$snapshot$root, setup$batch_id)
  review <- get_standard_review(setup$snapshot$root, setup$batch_id)
  testthat::expect_true(any(review_bulk_acceptance_ready(review$rows)))
  accepted <- bulk_accept_high_confidence_review(setup$snapshot$root, setup$batch_id)
  testthat::expect_identical(accepted$accepted, 1L)
  row <- accepted$review$rows[accepted$review$rows$import_row_id == setup$import_row_id, , drop = FALSE]
  testthat::expect_identical(row$final_action[[1L]], "add_new")
  testthat::expect_identical(row$review_status[[1L]], "approved")
  testthat::expect_identical(row$provider[[1L]], "manual")
  testthat::expect_equal(as.numeric(row$identity_confidence[[1L]]), 1)
})

testthat::test_that("bulk acceptance excludes ambiguous rows with multiple candidates", {
  second <- review_test_candidate(
    "Alternative caffeine", "222", "AAAAAAAAAAAAAA-BBBBBBBBBB-C", "CN", "CH5N", 0.55
  )
  setup <- new_review_setup(candidates = list(review_test_candidate(confidence = 0.60), second), selected_index = NULL)
  start_standard_review(setup$snapshot$root, setup$batch_id)
  accepted <- bulk_accept_high_confidence_review(setup$snapshot$root, setup$batch_id)
  testthat::expect_identical(accepted$accepted, 0L)
})

testthat::test_that("salt or solvate names are not treated as Review warnings", {
  setup <- new_review_setup(
    data = data.frame(name = "Example hydrochloride"),
    candidates = list(review_test_candidate(preferred_name = "Example hydrochloride"))
  )
  start_standard_review(setup$snapshot$root, setup$batch_id)
  detail <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  testthat::expect_false("salt_or_solvate_name" %in% detail$review_issues$issue_code)
  testthat::expect_identical(nrow(detail$review_issues), 0L)
  testthat::expect_identical(detail$selected_row$import_row_id, setup$import_row_id)
})

testthat::test_that("not-found hydrochloride rows use uploaded values at confidence 1 and bulk-accept leftover salt warnings", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Hydrochloride uploaded", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(
      name = "(+/-)-Salsolinol Hydrochloride",
      molecular_formula = "C10H13NO2",
      stringsAsFactors = FALSE
    ),
    source, row.names = FALSE, na = "", quote = TRUE
  )
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "salsolinol.csv")
  batch_id <- batch$batch$batch_id[[1L]]
  validated <- validate_standard_import_batch(snapshot$root, batch_id)
  testthat::expect_false("salt_or_solvate_name" %in% validated$issues$issue_code)
  conn <- db_connect_project(snapshot$root)
  rows <- db_get_standard_import_rows(conn, batch$batch$id[[1L]])
  db_finish_enrichment_row(
    conn, rows$id[[1L]],
    list(
      enrichment_status = "complete", resolution_status = "not_found", query_type = "name",
      query_value = "(+/-)-Salsolinol Hydrochloride", provider = NA_character_, message = "No hit",
      classification_status = "not_available", selected_candidate_fk = NA_integer_,
      identity_confidence = NA_real_
    ),
    utc_now()
  )
  db_finish_enrichment_batch(conn, batch$batch$id[[1L]], utc_now())
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO validation_issues(import_batch_fk, import_row_fk, issue_code, issue_type, field_name,",
      "severity, message, routed_to, action_status, created_at)",
      "VALUES (?, ?, 'salt_or_solvate_name', 'Salt or solvate', 'name', 'warning', 'legacy salt warning',",
      "'review', 'routed', ?)"
    ),
    params = list(batch$batch$id[[1L]], rows$id[[1L]], utc_now())
  )
  DBI::dbDisconnect(conn)

  start_standard_review(snapshot$root, batch_id)
  review <- get_standard_review(snapshot$root, batch_id)
  row <- review$rows[review$rows$import_row_id == rows$import_row_id[[1L]], , drop = FALSE]
  testthat::expect_identical(row$provider[[1L]], "manual")
  testthat::expect_equal(as.numeric(row$identity_confidence[[1L]]), 1)
  testthat::expect_identical(as.integer(row$review_issue_count[[1L]]), 0L)
  testthat::expect_true(review_bulk_acceptance_ready(row))
  accepted <- bulk_accept_high_confidence_review(snapshot$root, batch_id)
  testthat::expect_identical(accepted$accepted, 1L)
})

testthat::test_that("Review UI renders Option B compact card, auto-initializes, and hides clutter", {
  setup <- new_review_setup(
    data = data.frame(name = "Pyrrole-3-carboxylic acid", exact_mass = "111.032", stringsAsFactors = FALSE),
    candidates = list(list(
      provider = "pubchem", source_identifier = "101030", preferred_name = "Pyrrole-3-carboxylic acid",
      synonym = "Pyrrole-3-carboxylic acid", synonyms_json = jsonlite::toJSON("Pyrrole-3-carboxylic acid", auto_unbox = FALSE),
      cas_id = "931-03-3", pubchem_cid = "101030", inchikey = "DOYOPBSXEIZLRE-UHFFFAOYSA-N",
      canonical_smiles = "C1=CNC=C1C(=O)O", isomeric_smiles = "C1=CNC=C1C(=O)O",
      inchi = NA_character_, molecular_formula = "C5H5NO2",
      monoisotopic_mass = 111.032028402, molecular_weight = 111.1,
      hmdb_id = NA_character_, kegg_id = NA_character_, chebi_id = "CHEBI:68076",
      lipidmaps_id = NA_character_, kingdom = "Organic compounds", superclass = "Organoheterocyclic compounds",
      class = "Pyrroles", subclass = NA_character_, direct_parent = NA_character_,
      match_evidence_json = jsonlite::toJSON(list(query = "test"), auto_unbox = TRUE),
      confidence = 0.80, selected = 0L, cache_entry_fk = NA_integer_,
      alternative_parents_json = "[]", classification_status = "complete",
      classification_error = NA_character_, classyfire_cache_entry_fk = NA_integer_
    ))
  )
  suppressWarnings(
    shiny::testServer(
      mod_standards_review_server,
      args = list(
        current_project = shiny::reactive(setup$snapshot),
        current_batch_id = shiny::reactive(setup$batch_id)
      ),
      {
        session$flushReact()
        html <- paste(as.character(output$workspace), collapse = "\n")
        testthat::expect_match(html, "Re-check duplicates", fixed = TRUE)
        testthat::expect_match(html, "Approve 1 safe compound", fixed = TRUE)
        testthat::expect_match(html, "Export CSV", fixed = TRUE)
        testthat::expect_match(html, "Needs review (1)", fixed = TRUE)
        testthat::expect_match(html, "review-table-shell", fixed = TRUE)
        testthat::expect_match(html, "review_rows_dt", fixed = TRUE)

        detail_html <- paste(as.character(output$review_detail), collapse = "\n")
        testthat::expect_match(detail_html, "review-compact-card", fixed = TRUE)
        testthat::expect_match(detail_html, "Unique PubChem match", fixed = TRUE)
        testthat::expect_match(detail_html, "No duplicate", fixed = TRUE)
        testthat::expect_match(detail_html, "Edit fields", fixed = TRUE)
        testthat::expect_false(grepl("View all Candidate evidence", detail_html, fixed = TRUE))
        testthat::expect_false(grepl("Advanced field inspection and edits", detail_html, fixed = TRUE))
        testthat::expect_false(grepl("View Audit Trail", detail_html, fixed = TRUE))
        testthat::expect_false(grepl("review-candidate-radiogroup", detail_html, fixed = TRUE))
        testthat::expect_false(grepl("Uploaded: 111.032", detail_html, fixed = TRUE))

        action_html <- paste(as.character(output$review_decision_actions), collapse = "\n")
        testthat::expect_match(action_html, "Approve and add a new compound", fixed = TRUE)
        testthat::expect_false(grepl("Compound + Standard", action_html, fixed = TRUE))
      }
    )
  )
})

testthat::test_that("Approve adopts the dropdown Candidate without a separate Adopt click", {
  second <- review_test_candidate(
    "Alternative caffeine", "222", "AAAAAAAAAAAAAA-BBBBBBBBBB-C", "CN", "CH5N", 0.55
  )
  setup <- new_review_setup(
    candidates = list(review_test_candidate(confidence = 0.60), second),
    selected_index = NULL
  )
  start_standard_review(setup$snapshot$root, setup$batch_id)
  started <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  testthat::expect_true(is.na(started$selected_row$selected_candidate_fk[[1L]]))
  approved <- approve_recommended_standard_review(
    setup$snapshot$root, setup$batch_id, setup$import_row_id,
    candidate_id = setup$candidate_ids[[2L]]
  )
  testthat::expect_identical(approved$review$selected_row$final_action[[1L]], "add_new")
  testthat::expect_identical(
    approved$review$candidates$candidate_id[approved$review$candidates$selected == 1L][[1L]],
    setup$candidate_ids[[2L]]
  )
  formula <- approved$review$fields[approved$review$fields$field_name == "molecular_formula", , drop = FALSE]
  testthat::expect_identical(formula$final_value[[1L]], "CH5N")
})

testthat::test_that("Review shows candidate cards for multiple candidates and keeps Approve available", {
  second <- review_test_candidate(
    "Alternative caffeine", "222", "AAAAAAAAAAAAAA-BBBBBBBBBB-C", "CN", "CH5N", 0.55
  )
  setup <- new_review_setup(
    candidates = list(review_test_candidate(confidence = 0.60), second),
    selected_index = NULL
  )
  start_standard_review(setup$snapshot$root, setup$batch_id)
  suppressWarnings(shiny::testServer(
    mod_standards_review_server,
    args = list(
      current_project = shiny::reactive(setup$snapshot),
      current_batch_id = shiny::reactive(setup$batch_id)
    ),
    {
      session$setInputs(review_rows_dt_rows_selected = 1L)
      session$flushReact()
      detail_html <- paste(as.character(output$review_detail), collapse = "\n")
      testthat::expect_match(detail_html, "review-candidate-radiogroup", fixed = TRUE)
      testthat::expect_match(detail_html, "Uploaded values (as-is)", fixed = TRUE)
      testthat::expect_match(detail_html, "PubChem", fixed = TRUE)
      actions <- paste(as.character(output$review_decision_actions), collapse = "\n")
      testthat::expect_match(actions, "Approve and add a new compound", fixed = TRUE)
    }
  ))
})

testthat::test_that("Review UI offers Add new once uploaded values are available as a Candidate", {
  setup <- new_review_setup(candidates = list(), selected_index = NULL)
  start_standard_review(setup$snapshot$root, setup$batch_id)
  suppressWarnings(shiny::testServer(
    mod_standards_review_server,
    args = list(
      current_project = shiny::reactive(setup$snapshot),
      current_batch_id = shiny::reactive(setup$batch_id)
    ),
    {
      session$setInputs(review_rows_dt_rows_selected = 1L)
      session$flushReact()
      detail_html <- paste(as.character(output$review_detail), collapse = "\n")
      recommendation <- paste(as.character(output$review_recommendation_panel), collapse = "\n")
      actions <- paste(as.character(output$review_decision_actions), collapse = "\n")
      testthat::expect_match(detail_html, "Uploaded values", fixed = TRUE)
      testthat::expect_false(grepl("Confirm chemical identity first", recommendation, fixed = TRUE))
      testthat::expect_match(actions, "Approve and add a new compound", fixed = TRUE)
      testthat::expect_match(actions, "Skip", fixed = TRUE)
      testthat::expect_match(actions, "Reject", fixed = TRUE)
    }
  ))
})

testthat::test_that("Auto-advance selects the next undecided compound after saving a decision", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Auto advance demo", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(name = c("Compound Alpha", "Compound Beta"), exact_mass = c("120.05", "150.06"), stringsAsFactors = FALSE),
    source, row.names = FALSE, na = "", quote = TRUE
  )
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "two.csv")
  batch_id <- batch$batch$batch_id[[1L]]
  validate_standard_import_batch(snapshot$root, batch_id)
  conn <- db_connect_project(snapshot$root)
  rows <- db_get_standard_import_rows(conn, batch$batch$id[[1L]])
  for (i in seq_len(nrow(rows))) {
    db_finish_enrichment_row(
      conn, rows$id[[i]],
      list(
        enrichment_status = "complete", resolution_status = "not_found", query_type = "name",
        query_value = rows$name[[i]], provider = NA_character_, message = "No hit",
        classification_status = "not_available", selected_candidate_fk = NA_integer_,
        identity_confidence = NA_real_
      ),
      utc_now()
    )
  }
  db_finish_enrichment_batch(conn, batch$batch$id[[1L]], utc_now())
  DBI::dbDisconnect(conn)

  suppressWarnings(shiny::testServer(
    mod_standards_review_server,
    args = list(
      current_project = shiny::reactive(snapshot),
      current_batch_id = shiny::reactive(batch_id)
    ),
    {
      session$flushReact()
      testthat::expect_identical(selected_import_row_id(), rows$import_row_id[[1L]])
      session$setInputs(auto_advance_review = TRUE, approve_review_decision = 1L)
      session$flushReact()
      testthat::expect_identical(selected_import_row_id(), rows$import_row_id[[2L]])
    }
  ))
})

testthat::test_that("Review table width is contained without auto-width feedback", {
  review_source <- paste(readLines(file.path(project_test_root, "R", "mod_standards_review.R")), collapse = "\n")
  review_css <- paste(readLines(file.path(project_test_root, "www", "app.css")), collapse = "\n")

  testthat::expect_match(review_source, 'class = "review-table-shell"', fixed = TRUE)
  testthat::expect_match(review_source, 'width = "100%", extensions = "FixedColumns"', fixed = TRUE)
  testthat::expect_match(review_source, "scrollX = TRUE, autoWidth = FALSE", fixed = TRUE)
  testthat::expect_match(review_css, ".review-table-shell", fixed = TRUE)
  testthat::expect_match(review_css, "min-width: 0;", fixed = TRUE)
  testthat::expect_false(grepl("link_new_standard", review_source, fixed = TRUE))
  testthat::expect_false(grepl("update_existing_standard", review_source, fixed = TRUE))
  testthat::expect_false(grepl("selected_standard_id", review_source, fixed = TRUE))
})

arginine_conflict_setup <- function() {
  setup <- new_review_setup(
    data = data.frame(
      name = "L(+)-Arginine hydrochloride",
      molecular_formula = "C6H14N4O2",
      exact_mass = "174.1117",
      stringsAsFactors = FALSE
    ),
    candidates = list(
      review_test_candidate(
        preferred_name = "L-arginine",
        pubchem_cid = "6322",
        inchikey = "ODKSFYDXXFIFQN-BYPYZUCNSA-N",
        canonical_smiles = "C(CC(N)C(=O)O)CN=C(N)N",
        molecular_formula = "C6H14N4O2",
        confidence = 0.60
      ),
      review_test_candidate(
        preferred_name = "L-arginine hydrochloride",
        pubchem_cid = "66250",
        inchikey = "KWTQSDFJBZSWSE-UHFFFAOYSA-N",
        canonical_smiles = "Cl.C(CC(N)C(=O)O)CN=C(N)N",
        molecular_formula = "C6H15ClN4O2",
        confidence = 0.60
      )
    ),
    selected_index = NULL
  )
  conn <- db_connect_project(setup$snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbExecute(
    conn,
    paste(
      "UPDATE standard_import_rows SET resolution_status = 'conflict',",
      "enrichment_message = ? WHERE import_row_id = ?"
    ),
    params = list("Candidate conflicts with user identifier: molecular_formula.", setup$import_row_id)
  )
  setup
}

testthat::test_that("bulk acceptance excludes conflict rows that still have external candidates", {
  setup <- arginine_conflict_setup()
  start_standard_review(setup$snapshot$root, setup$batch_id)
  accepted <- bulk_accept_high_confidence_review(setup$snapshot$root, setup$batch_id)
  testthat::expect_identical(accepted$accepted, 0L)
  testthat::expect_identical(accepted$review$summary$auto_resolved, 0L)
})

testthat::test_that("review identity evidence compares uploaded values with unselected candidates", {
  setup <- arginine_conflict_setup()
  detail <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  evidence <- review_identity_evidence(detail$selected_row, detail$candidates)
  formula <- evidence$comparison[evidence$comparison$field == "molecular_formula", , drop = FALSE]
  mass <- evidence$comparison[evidence$comparison$field == "monoisotopic_mass", , drop = FALSE]
  testthat::expect_identical(evidence$conflict_fields, "molecular_formula")
  testthat::expect_match(evidence$message, "molecular_formula", fixed = TRUE)
  testthat::expect_identical(formula$uploaded[[1L]], "C6H14N4O2")
  testthat::expect_identical(formula$candidate_1[[1L]], "C6H14N4O2")
  testthat::expect_identical(formula$candidate_2[[1L]], "C6H15ClN4O2")
  testthat::expect_true(isTRUE(formula$mismatch[[1L]]))
  testthat::expect_identical(mass$uploaded[[1L]], "174.1117")
  formula_field <- detail$fields[detail$fields$field_name == "molecular_formula", , drop = FALSE]
  mass_field <- detail$fields[detail$fields$field_name == "monoisotopic_mass", , drop = FALSE]
  testthat::expect_identical(formula_field$input_value[[1L]], "C6H14N4O2")
  testthat::expect_identical(mass_field$input_value[[1L]], "174.1117")
})

testthat::test_that("Review detail shows uploaded values and conflict fields before a candidate is selected", {
  setup <- arginine_conflict_setup()
  start_standard_review(setup$snapshot$root, setup$batch_id)
  suppressWarnings(shiny::testServer(
    mod_standards_review_server,
    args = list(
      current_project = shiny::reactive(setup$snapshot),
      current_batch_id = shiny::reactive(setup$batch_id)
    ),
    {
      session$setInputs(review_rows_dt_rows_selected = 1L)
      session$flushReact()
      detail_html <- paste(as.character(output$review_detail), collapse = "\n")
      testthat::expect_match(detail_html, "Candidate conflicts with user identifier: molecular_formula", fixed = TRUE)
      testthat::expect_match(detail_html, "Uploaded values", fixed = TRUE)
      comparison <- paste(as.character(output$identity_comparison_table), collapse = "\n")
      testthat::expect_match(comparison, "C6H14N4O2", fixed = TRUE)
      testthat::expect_match(comparison, "C6H15ClN4O2", fixed = TRUE)
      testthat::expect_match(comparison, "174.1117", fixed = TRUE)
    }
  ))
})

testthat::test_that("conflict review start creates and selects a manual candidate without dropping PubChem hits", {
  setup <- arginine_conflict_setup()
  started <- start_standard_review(setup$snapshot$root, setup$batch_id)
  detail <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  testthat::expect_identical(nrow(detail$candidates), 3L)
  testthat::expect_identical(sum(detail$candidates$provider == "pubchem"), 2L)
  selected <- detail$candidates[detail$candidates$selected == 1L, , drop = FALSE]
  testthat::expect_identical(nrow(selected), 1L)
  testthat::expect_identical(selected$provider[[1L]], "manual")
  testthat::expect_identical(selected$molecular_formula[[1L]], "C6H14N4O2")
  testthat::expect_false(is.na(started$rows$candidate_id[[1L]]))
  restarted <- start_standard_review(setup$snapshot$root, setup$batch_id)
  restarted_detail <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  testthat::expect_identical(nrow(restarted_detail$candidates), 3L)
  testthat::expect_identical(sum(restarted_detail$candidates$provider == "manual"), 1L)
  testthat::expect_identical(restarted$rows$candidate_id[[1L]], started$rows$candidate_id[[1L]])
})

testthat::test_that("not_found review start creates and selects a manual candidate from uploaded values", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Not found manual", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(name = "Mass only", exact_mass = "194.080376"), source, row.names = FALSE, na = "", quote = TRUE)
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "mass.csv")
  batch_id <- batch$batch$batch_id[[1L]]
  validated <- validate_standard_import_batch(snapshot$root, batch_id)
  testthat::expect_identical(validated$errors, 0L)
  conn <- db_connect_project(snapshot$root)
  rows <- db_get_standard_import_rows(conn, batch$batch$id[[1L]])
  db_finish_enrichment_row(
    conn, rows$id[[1L]],
    list(
      enrichment_status = "complete", resolution_status = "not_found", query_type = "name",
      query_value = "Mass only", provider = NA_character_, message = "No hit",
      classification_status = "not_available", selected_candidate_fk = NA_integer_,
      identity_confidence = NA_real_
    ),
    utc_now()
  )
  db_finish_enrichment_batch(conn, batch$batch$id[[1L]], utc_now())
  DBI::dbDisconnect(conn)
  started <- start_standard_review(snapshot$root, batch_id)
  detail <- get_standard_review(snapshot$root, batch_id, rows$import_row_id[[1L]])
  testthat::expect_identical(nrow(detail$candidates), 1L)
  testthat::expect_identical(detail$candidates$provider[[1L]], "manual")
  testthat::expect_identical(detail$candidates$selected[[1L]], 1L)
  testthat::expect_equal(as.numeric(detail$candidates$monoisotopic_mass[[1L]]), 194.080376)
  testthat::expect_false(is.na(started$rows$candidate_id[[1L]]))
})

testthat::test_that("review start upgrades existing manual uploaded-value confidence to 1", {
  setup <- not_found_review_setup()
  conn <- db_connect_project(setup$snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_standard_import_batch_record(conn, setup$batch_id)
  row <- db_get_review_row(conn, batch$id[[1L]], setup$import_row_id)
  now <- utc_now()
  values <- manual_candidate_values(row)
  values$confidence <- 0.50
  inserted <- db_insert_compound_candidate(conn, row$id[[1L]], values, now)
  DBI::dbExecute(
    conn, "UPDATE compound_candidates SET confidence = 0.50, updated_at = ? WHERE id = ?",
    params = list(now, inserted$id)
  )
  candidate <- db_get_review_candidate(conn, row$id[[1L]], inserted$candidate_id)
  candidate$confidence[[1L]] <- 0.50
  db_mark_candidate_selected(conn, row$id[[1L]], candidate$id[[1L]], "system", NULL, now)
  db_update_row_selected_candidate(conn, row$id[[1L]], candidate, now)
  DBI::dbDisconnect(conn)
  on.exit(NULL)
  started <- start_standard_review(setup$snapshot$root, setup$batch_id)
  row <- started$rows[started$rows$import_row_id == setup$import_row_id, , drop = FALSE]
  testthat::expect_identical(row$provider[[1L]], "manual")
  testthat::expect_equal(as.numeric(row$identity_confidence[[1L]]), 1)
})

testthat::test_that("ambiguous unselected candidates also get an unselected uploaded-values candidate", {
  second <- review_test_candidate(
    "Alternative caffeine", "222", "AAAAAAAAAAAAAA-BBBBBBBBBB-C", "CN", "CH5N", 0.55
  )
  setup <- new_review_setup(candidates = list(review_test_candidate(confidence = 0.60), second), selected_index = NULL)
  started <- start_standard_review(setup$snapshot$root, setup$batch_id)
  testthat::expect_true(is.na(started$rows$candidate_id[[1L]]))
  detail <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  testthat::expect_identical(nrow(detail$candidates), 3L)
  testthat::expect_true("manual" %in% detail$candidates$provider)
  testthat::expect_identical(sum(detail$candidates$selected), 0L)
  testthat::expect_identical(sum(detail$candidates$provider == "manual"), 1L)
})

testthat::test_that("unique resolved rows do not get an extra uploaded-values candidate", {
  setup <- new_review_setup()
  start_standard_review(setup$snapshot$root, setup$batch_id)
  detail <- get_standard_review(setup$snapshot$root, setup$batch_id, setup$import_row_id)
  testthat::expect_identical(nrow(detail$candidates), 1L)
  testthat::expect_false("manual" %in% detail$candidates$provider)
})

testthat::test_that("InChIKey prefix from CIR is accepted and can be adopted from an unselected candidate", {
  testthat::expect_true(valid_inchikey("InChIKey=RYYVLZVUVIJVGH-UHFFFAOYSA-N"))
  testthat::expect_identical(
    normalize_inchikey("InChIKey=RYYVLZVUVIJVGH-UHFFFAOYSA-N"),
    "RYYVLZVUVIJVGH-UHFFFAOYSA-N"
  )
  cir <- cir_candidate(
    list(
      query_type = "name", query_value = "Caffeine",
      inchi = "InChI=1S/C8H10N4O2",
      inchikey = "InChIKey=RYYVLZVUVIJVGH-UHFFFAOYSA-N",
      smiles = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
      cache_entry_id = NA_integer_
    ),
    "Caffeine"
  )
  testthat::expect_identical(cir$inchikey, "RYYVLZVUVIJVGH-UHFFFAOYSA-N")

  setup <- arginine_conflict_setup()
  conn <- db_connect_project(setup$snapshot$root)
  import_row <- DBI::dbGetQuery(
    conn, "SELECT id FROM standard_import_rows WHERE import_row_id = ?",
    params = list(setup$import_row_id)
  )
  cir_id <- db_insert_compound_candidate(
    conn, import_row$id[[1L]],
    review_test_candidate(
      preferred_name = "CIR arginine",
      pubchem_cid = NA_character_,
      inchikey = "InChIKey=ODKSFYDXXFIFQN-BYPYZUCNSA-N",
      canonical_smiles = "C(CC(N)C(=O)O)CN=C(N)N",
      molecular_formula = "C6H14N4O2",
      confidence = 0.60
    ),
    utc_now()
  )
  DBI::dbExecute(
    conn, "UPDATE compound_candidates SET provider = 'cir' WHERE candidate_id = ?",
    params = list(cir_id$candidate_id)
  )
  DBI::dbDisconnect(conn)
  start_standard_review(setup$snapshot$root, setup$batch_id)
  adopted <- select_review_field_source(
    setup$snapshot$root, setup$batch_id, setup$import_row_id,
    "inchikey", paste0("candidate:", cir_id$candidate_id)
  )
  inchikey <- adopted$fields[adopted$fields$field_name == "inchikey", , drop = FALSE]
  testthat::expect_identical(inchikey$final_value[[1L]], "ODKSFYDXXFIFQN-BYPYZUCNSA-N")
  testthat::expect_identical(inchikey$final_source[[1L]], "cir")
})
