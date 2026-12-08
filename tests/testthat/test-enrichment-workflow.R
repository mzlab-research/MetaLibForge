fixture_http_response <- function(url, status = 200L, content = "", content_type = "application/json") {
  list(status_code = status, content = content, content_type = content_type, url = url)
}

fixture_pubchem_property <- function(cid) {
  properties <- list(
    `2519` = list(
      CID = 2519, Title = "Caffeine", IUPACName = "1,3,7-trimethylpurine-2,6-dione",
      ConnectivitySMILES = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
      SMILES = "CN1C=NC2=C1C(=O)N(C(=O)N2C)C",
      InChI = "InChI=1S/C8H10N4O2", InChIKey = "RYYVLZVUVIJVGH-UHFFFAOYSA-N",
      MolecularFormula = "C8H10N4O2", MonoisotopicMass = 194.080376, MolecularWeight = 194.19
    ),
    `311` = list(
      CID = 311, Title = "Citric acid", SMILES = "C(C(=O)O)C(CC(=O)O)(C(=O)O)O",
      InChIKey = "KRKNYBCHXYNGOX-UHFFFAOYSA-N", MolecularFormula = "C6H8O7",
      MonoisotopicMass = 192.027003, MolecularWeight = 192.12
    ),
    `222` = list(
      CID = 222, Title = "Alternative caffeine candidate", SMILES = "CN",
      InChIKey = "AAAAAAAAAAAAAA-BBBBBBBBBB-C", MolecularFormula = "CH5N",
      MonoisotopicMass = 31.042199, MolecularWeight = 31.06
    )
  )
  properties[[as.character(cid)]]
}

fixture_transport_factory <- function(mode = c("unique", "multiple", "cir_fallback", "classyfire_failure", "cir_only")) {
  mode <- match.arg(mode)
  state <- new.env(parent = emptyenv())
  state$calls <- character()
  transport <- function(url) {
    state$calls <- c(state$calls, url)
    if (grepl("classyfire", url, fixed = TRUE)) {
      if (mode == "classyfire_failure") return(fixture_http_response(url, 503L, "unavailable", "text/plain"))
      return(fixture_http_response(url, content = jsonlite::toJSON(list(
        kingdom = list(name = "Organic compounds"),
        superclass = list(name = "Organoheterocyclic compounds"),
        class = list(name = "Imidazopyrimidines"),
        subclass = list(name = "Purines"),
        direct_parent = list(name = "Xanthines"),
        alternative_parents = list(list(name = "Methylxanthines"))
      ), auto_unbox = TRUE)))
    }
    if (grepl("cactus.nci.nih.gov|/chemical/structure/", url)) {
      if (!mode %in% c("cir_fallback", "cir_only")) return(fixture_http_response(url, 404L, "not found", "text/plain"))
      value <- if (grepl("/stdinchi$", url)) {
        "InChI=1S/C8H10N4O2"
      } else if (grepl("/stdinchikey$", url)) {
        "RYYVLZVUVIJVGH-UHFFFAOYSA-N"
      } else {
        "CN1C=NC2=C1C(=O)N(C(=O)N2C)C"
      }
      return(fixture_http_response(url, content = value, content_type = "text/plain"))
    }
    if (grepl("/cids/JSON", url, fixed = TRUE)) {
      if (mode == "cir_only") {
        return(fixture_http_response(url, 404L, "not found", "application/json"))
      }
      if (mode == "cir_fallback" && grepl("/compound/name/", url, fixed = TRUE)) {
        return(fixture_http_response(url, 404L, "not found", "application/json"))
      }
      cids <- if (mode == "multiple" && grepl("/compound/name/", url, fixed = TRUE)) c(2519L, 222L) else 2519L
      return(fixture_http_response(url, content = jsonlite::toJSON(list(IdentifierList = list(CID = cids)), auto_unbox = TRUE)))
    }
    if (grepl("/property/", url, fixed = TRUE)) {
      cid <- sub("^.*?/compound/cid/([0-9]+)/property/.*$", "\\1", url)
      property <- fixture_pubchem_property(cid)
      return(fixture_http_response(url, content = jsonlite::toJSON(list(PropertyTable = list(Properties = list(property))), auto_unbox = TRUE)))
    }
    if (grepl("/synonyms/JSON", url, fixed = TRUE)) {
      cid <- sub("^.*?/compound/cid/([0-9]+)/synonyms/JSON.*$", "\\1", url)
      synonyms <- if (cid == "2519") c("Caffeine", "58-08-2", "HMDB0001847", "KEGG C07481", "CHEBI:27732") else c("Alternative caffeine candidate")
      return(fixture_http_response(url, content = jsonlite::toJSON(list(
        InformationList = list(Information = list(list(CID = as.integer(cid), Synonym = synonyms)))
      ), auto_unbox = TRUE)))
    }
    fixture_http_response(url, 404L, "not found", "text/plain")
  }
  list(transport = transport, state = state)
}

new_enrichment_batch <- function(name = "Caffeine", extra = list()) {
  parent <- new_test_parent()
  snapshot <- create_project(parent, paste("Enrichment", name), ion_modes = c("positive", "negative"))
  source <- tempfile(fileext = ".csv")
  data <- data.frame(name = name, stringsAsFactors = FALSE)
  for (field in names(extra)) data[[field]] <- extra[[field]]
  utils::write.csv(data, source, row.names = FALSE, na = "", quote = TRUE)
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "enrichment.csv")
  validate_standard_import_batch(snapshot$root, batch$batch$batch_id[[1L]])
  list(snapshot = snapshot, batch_id = batch$batch$batch_id[[1L]])
}

testthat::test_that("enrichment migrations add state, cache metadata and observable progress", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Enrichment migration", ion_modes = "positive")
  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  testthat::expect_true(all(c(
    "enrichment_query_type", "enrichment_provider", "classification_status", "enriched_at"
  ) %in% DBI::dbListFields(conn, "standard_import_rows")))
  testthat::expect_true(all(c(
    "synonyms_json", "classification_status", "classification_error", "classyfire_cache_entry_fk"
  ) %in% DBI::dbListFields(conn, "compound_candidates")))
  testthat::expect_true(all(c("response_content_type", "last_accessed_at") %in% DBI::dbListFields(conn, "api_cache_entries")))
  testthat::expect_true(all(c(
    "enrichment_progress_status", "enrichment_task_type", "enrichment_total_rows",
    "enrichment_completed_rows", "enrichment_current_import_row_id", "enrichment_current_name",
    "enrichment_progress_message", "enrichment_heartbeat_at"
  ) %in% DBI::dbListFields(conn, "import_batches")))
})

testthat::test_that("API cache stores raw responses and prevents a repeated request", {
  setup <- new_enrichment_batch()
  conn <- db_connect_project(setup$snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  fixture <- fixture_transport_factory("unique")
  url <- "https://example.test/compound/name/caffeine/cids/JSON"
  first <- cached_api_get(setup$snapshot$root, conn, "pubchem", "cids_name", "Caffeine", url, transport = fixture$transport)
  second <- cached_api_get(setup$snapshot$root, conn, "pubchem", "cids_name", "Caffeine", url, transport = fixture$transport)
  testthat::expect_false(first$from_cache)
  testthat::expect_true(second$from_cache)
  testthat::expect_length(fixture$state$calls, 1L)
  path <- file.path(setup$snapshot$root, first$relative_path)
  testthat::expect_true(file.exists(path))
  entry <- db_get_api_cache_entry(conn, "pubchem", "cids_name", "caffeine")
  testthat::expect_identical(entry$response_checksum_sha256[[1L]], digest::digest(file = path, algo = "sha256"))
  testthat::expect_false(startsWith(entry$response_relative_path[[1L]], "/"))
})

testthat::test_that("PubChem parses current SMILES fields and persists provenance without formal writes", {
  setup <- new_enrichment_batch()
  fixture <- fixture_transport_factory("unique")
  result <- enrich_standard_import_batch(setup$snapshot$root, setup$batch_id, transports = fixture$transport)
  row <- result$rows[result$rows$validation_disposition == "included", , drop = FALSE]
  testthat::expect_identical(row$resolution_status[[1L]], "resolved")
  testthat::expect_identical(row$resolved_name[[1L]], "Caffeine")
  testthat::expect_identical(row$classification_status[[1L]], "complete")
  testthat::expect_identical(result$candidates$canonical_smiles[[1L]], "CN1C=NC2=C1C(=O)N(C(=O)N2C)C")
  testthat::expect_identical(result$candidates$hmdb_id[[1L]], "HMDB0001847")
  testthat::expect_true(all(c("preferred_name", "inchikey", "molecular_formula", "class") %in% result$provenance$field_name))
  testthat::expect_true(all(c("pubchem", "classyfire") %in% result$provenance$source))
  reopened <- project_snapshot(setup$snapshot$root)
  testthat::expect_identical(reopened$counts$compounds, 0)
  testthat::expect_identical(reopened$counts$standards, 0)
  testthat::expect_identical(reopened$project$method_locked[[1L]], 0L)
})

testthat::test_that("structure queries are safely encoded as one URL path component", {
  encoded <- api_path_component("C/C=C\\C(=O)O")
  testthat::expect_false(grepl("/", encoded, fixed = TRUE))
  testthat::expect_match(encoded, "%2F", fixed = TRUE)
  testthat::expect_match(encoded, "%5C", fixed = TRUE)
})

testthat::test_that("multiple PubChem candidates are all retained and none is silently selected", {
  setup <- new_enrichment_batch()
  fixture <- fixture_transport_factory("multiple")
  result <- enrich_standard_import_batch(setup$snapshot$root, setup$batch_id, transports = fixture$transport)
  testthat::expect_identical(result$rows$resolution_status[[1L]], "ambiguous")
  testthat::expect_identical(result$rows$candidate_count[[1L]], 2L)
  testthat::expect_identical(sum(result$candidates$selected), 0L)
  testthat::expect_true(all(result$candidates$confidence <= 0.60))
  testthat::expect_match(result$rows$enrichment_message[[1L]], "the first hit was not auto-selected", fixed = TRUE)
  testthat::expect_identical(nrow(result$provenance), 0L)
})

testthat::test_that("uploaded formula or mass drops completely mismatched PubChem candidates", {
  setup <- new_enrichment_batch("Caffeine", extra = list(molecular_formula = "C8H10N4O2", exact_mass = "194.0804"))
  fixture <- fixture_transport_factory("multiple")
  result <- enrich_standard_import_batch(setup$snapshot$root, setup$batch_id, transports = fixture$transport)
  testthat::expect_identical(result$rows$candidate_count[[1L]], 1L)
  testthat::expect_identical(result$candidates$preferred_name[[1L]], "Caffeine")
  testthat::expect_identical(result$candidates$molecular_formula[[1L]], "C8H10N4O2")
  testthat::expect_false("CH5N" %in% result$candidates$molecular_formula)
})

testthat::test_that("name-only uploads keep mismatched PubChem candidates", {
  setup <- new_enrichment_batch()
  fixture <- fixture_transport_factory("multiple")
  result <- enrich_standard_import_batch(setup$snapshot$root, setup$batch_id, transports = fixture$transport)
  testthat::expect_identical(result$rows$candidate_count[[1L]], 2L)
  testthat::expect_true("CH5N" %in% result$candidates$molecular_formula)
})

testthat::test_that("CIR-only candidates missing formula and mass are kept when the upload has both", {
  setup <- new_enrichment_batch(
    "Mannoheptulopyranose (Mannoheptulose)",
    extra = list(molecular_formula = "C7H14O7", exact_mass = "210.074")
  )
  fixture <- fixture_transport_factory("cir_only")
  result <- enrich_standard_import_batch(setup$snapshot$root, setup$batch_id, transports = fixture$transport)
  testthat::expect_identical(nrow(result$candidates), 1L)
  testthat::expect_identical(result$candidates$provider[[1L]], "cir")
  testthat::expect_true(is.na(result$candidates$molecular_formula[[1L]]) || !nzchar(result$candidates$molecular_formula[[1L]]))
})

testthat::test_that("CIR can resolve a name to InChIKey and retry PubChem", {
  setup <- new_enrichment_batch("Alias not found directly")
  fixture <- fixture_transport_factory("cir_fallback")
  result <- enrich_standard_import_batch(setup$snapshot$root, setup$batch_id, transports = fixture$transport)
  testthat::expect_identical(result$rows$resolution_status[[1L]], "ambiguous")
  testthat::expect_identical(result$rows$enrichment_provider[[1L]], "pubchem+cir")
  testthat::expect_identical(result$candidates$pubchem_cid[[1L]], "2519")
  testthat::expect_identical(result$candidates$selected[[1L]], 0L)
  testthat::expect_match(result$rows$enrichment_message[[1L]], "confirm it in Review")
  evidence <- jsonlite::fromJSON(result$candidates$match_evidence_json[[1L]])
  testthat::expect_true(isTRUE(evidence$cir_fallback))
  testthat::expect_lte(result$candidates$confidence[[1L]], 0.72)
})

testthat::test_that("ClassyFire failure is cached but does not fail identity resolution", {
  setup <- new_enrichment_batch()
  fixture <- fixture_transport_factory("classyfire_failure")
  result <- enrich_standard_import_batch(setup$snapshot$root, setup$batch_id, transports = fixture$transport)
  testthat::expect_identical(result$rows$resolution_status[[1L]], "resolved")
  testthat::expect_identical(result$rows$enrichment_status[[1L]], "complete")
  testthat::expect_identical(result$rows$classification_status[[1L]], "failed")
  testthat::expect_identical(result$candidates$classification_status[[1L]], "failed")
  testthat::expect_match(result$candidates$classification_error[[1L]], "ClassyFire")
  cache_files <- list.files(file.path(setup$snapshot$root, "cache", "classyfire"), full.names = TRUE)
  testthat::expect_gte(length(cache_files), 2L)
})

testthat::test_that("enrichment persists observable row-level progress and heartbeat", {
  setup <- new_enrichment_batch()
  fixture <- fixture_transport_factory("unique")
  observed <- NULL
  result <- enrich_standard_import_batch(
    setup$snapshot$root, setup$batch_id, transports = fixture$transport,
    progress = function(i, total, row) {
      observed <<- get_standard_enrichment_progress(setup$snapshot$root, setup$batch_id)
    }
  )
  testthat::expect_identical(observed$enrichment_progress_status[[1L]], "running")
  testthat::expect_identical(observed$enrichment_total_rows[[1L]], 1L)
  testthat::expect_identical(observed$enrichment_completed_rows[[1L]], 0L)
  testthat::expect_identical(observed$enrichment_current_name[[1L]], "Caffeine")
  testthat::expect_false(is.na(observed$enrichment_heartbeat_at[[1L]]))
  final <- result$progress
  testthat::expect_identical(final$enrichment_progress_status[[1L]], "complete")
  testthat::expect_identical(final$enrichment_completed_rows[[1L]], final$enrichment_total_rows[[1L]])
  testthat::expect_match(final$enrichment_progress_message[[1L]], "Enrichment finished")
})

testthat::test_that("heartbeat age identifies fresh and stale tasks", {
  now <- as.POSIXct("2026-08-22 08:02:00", tz = "UTC")
  testthat::expect_equal(enrichment_heartbeat_age("2026-08-22T08:01:30Z", now), 30)
  testthat::expect_equal(enrichment_heartbeat_age("2026-08-22T07:59:00Z", now), 180)
  testthat::expect_identical(enrichment_heartbeat_age(NA_character_, now), Inf)
})

testthat::test_that("validation Errors block enrichment and excluded rows are skipped", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Enrichment eligibility", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(name = c("", "Caffeine"), notes = c("blank-name", "ok"), stringsAsFactors = FALSE),
    source, row.names = FALSE, na = ""
  )
  batch <- create_standard_import_batch(snapshot$root, source)
  batch_id <- batch$batch$batch_id[[1L]]
  invalid <- validate_standard_import_batch(snapshot$root, batch_id)
  testthat::expect_error(enrich_standard_import_batch(snapshot$root, batch_id), "Error")
  blank_name <- is.na(invalid$rows$name) | !nzchar(trimws(as.character(invalid$rows$name)))
  bad_row <- invalid$rows$import_row_id[blank_name]
  testthat::expect_length(bad_row, 1L)
  set_standard_import_row_disposition(snapshot$root, batch_id, bad_row, "excluded", "invalid row")
  validate_standard_import_batch(snapshot$root, batch_id)
  fixture <- fixture_transport_factory("unique")
  result <- enrich_standard_import_batch(snapshot$root, batch_id, transports = fixture$transport)
  testthat::expect_identical(result$summary$total, 1L)
  excluded <- result$rows[result$rows$validation_disposition == "excluded", , drop = FALSE]
  testthat::expect_identical(excluded$enrichment_status[[1L]], "not_required")
  testthat::expect_identical(sum(result$candidates$input_name == "Caffeine"), 1L)
})

testthat::test_that("editing an enriched identity field invalidates stale candidates and suggestions", {
  setup <- new_enrichment_batch()
  fixture <- fixture_transport_factory("unique")
  enriched <- enrich_standard_import_batch(setup$snapshot$root, setup$batch_id, transports = fixture$transport)
  import_row_id <- enriched$rows$import_row_id[[1L]]
  testthat::expect_identical(nrow(enriched$candidates), 1L)
  update_standard_import_field(setup$snapshot$root, setup$batch_id, import_row_id, "name", "Citric acid")
  invalidated <- get_standard_enrichment(setup$snapshot$root, setup$batch_id)
  testthat::expect_identical(invalidated$rows$enrichment_status[[1L]], "pending")
  testthat::expect_identical(invalidated$rows$resolution_status[[1L]], "pending")
  testthat::expect_identical(invalidated$rows$candidate_count[[1L]], 0L)
  testthat::expect_identical(nrow(invalidated$candidates), 0L)
  testthat::expect_identical(nrow(invalidated$provenance), 0L)
})

testthat::test_that("Enrich UI exposes eligibility, actions, table and candidate detail", {
  setup <- new_enrichment_batch()
  suppressWarnings(
    shiny::testServer(
      mod_standards_server,
      args = list(current_project = shiny::reactive(setup$snapshot)),
      {
        session$setInputs(batch_to_resume = setup$batch_id, resume_batch = 1)
        session$flushReact()
        html <- paste(as.character(output$enrichment_workspace), collapse = "\n")
        testthat::expect_match(html, "Start / resume enrichment", fixed = TRUE)
        testthat::expect_match(html, "Retry failed / not found", fixed = TRUE)
        testthat::expect_match(html, "Retry ClassyFire only", fixed = TRUE)
        testthat::expect_match(html, "enrichment_rows_dt", fixed = TRUE)
        testthat::expect_match(html, "Where are multiple Candidates handled", fixed = TRUE)
        testthat::expect_match(html, "Review &amp; Deduplicate", fixed = TRUE)
        testthat::expect_match(html, "enrichment_progress_panel", fixed = TRUE)
        progress_html <- paste(as.character(output$enrichment_progress_panel), collapse = "\n")
        testthat::expect_match(progress_html, "enrichment-progress-card", fixed = TRUE)
        testthat::expect_match(progress_html, "<small>", fixed = TRUE)
      }
    )
  )
})
