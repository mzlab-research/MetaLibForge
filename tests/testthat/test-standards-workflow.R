testthat::test_that("migration 002 creates persistent Standards workflow tables and IDs", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Standards Schema", ion_modes = c("positive", "negative"))
  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  testthat::expect_true(all(c(
    "standard_import_rows", "validation_issues", "compound_candidates",
    "field_provenance", "duplicate_matches", "api_cache_entries"
  ) %in% DBI::dbListTables(conn)))
  testthat::expect_true(all(c(
    "issue_type", "duplicate_group_id", "routed_to", "action_status"
  ) %in% DBI::dbListFields(conn, "validation_issues")))
  testthat::expect_true(all(c(
    "validation_disposition", "disposition_note", "disposition_at"
  ) %in% DBI::dbListFields(conn, "standard_import_rows")))
  sequences <- DBI::dbGetQuery(conn, "SELECT entity_type FROM id_sequences")$entity_type
  testthat::expect_true(all(c("IMPORT_ROW", "CANDIDATE") %in% sequences))
})

testthat::test_that("CSV import is copied, staged, portable and does not lock the method", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Standards CSV", ion_modes = "positive")
  source <- file.path(project_test_root, "demo", "mix_c_10", "mix_c_10_compounds.csv")

  batch <- create_standard_import_batch(
    snapshot$root, source, source_file_name = "my standards.csv",
    batch_name = "Demo batch", import_mode = "new"
  )
  row <- batch$batch
  copied <- file.path(snapshot$root, row$source_relative_path[[1L]])
  testthat::expect_true(file.exists(copied))
  testthat::expect_match(row$source_relative_path[[1L]], "^imports/standards/BAT[0-9]{6}/original/")
  testthat::expect_identical(nrow(batch$rows), 10L)
  testthat::expect_true(all(grepl("^IMP[0-9]{6}$", batch$rows$import_row_id)))
  testthat::expect_identical(row$source_checksum_sha256[[1L]], digest::digest(file = source, algo = "sha256"))

  reopened <- open_project(snapshot$root)
  resumed <- get_standard_import_batch(reopened$root, row$batch_id[[1L]])
  testthat::expect_identical(nrow(resumed$rows), 10L)
  testthat::expect_identical(reopened$project$method_locked[[1L]], 0L)
  testthat::expect_identical(reopened$counts$compounds, 0)
  testthat::expect_identical(reopened$counts$standards, 0)

  updated <- save_method_configuration(
    snapshot$root,
    method = list(column_name = "Still editable"),
    ion_modes = "positive",
    gradient = empty_gradient(),
    ms_methods = list(positive = default_ms_method("positive"))
  )
  testthat::expect_identical(updated$method$column_name[[1L]], "Still editable")
})

testthat::test_that("Excel standards sheet is parsed as text and matches the demo schema", {
  testthat::skip_if_not_installed("readxl")
  source <- file.path(project_test_root, "demo", "mix_c_10", "mix_c_10_compounds.xlsx")
  parsed <- read_standard_upload(source)
  testthat::expect_identical(parsed$sheet_name, "standards")
  testthat::expect_identical(parsed$row_count, 10L)
  testthat::expect_identical(names(parsed$data), standards_template_fields())
  testthat::expect_true(all(!is.na(parsed$data$name) & nzchar(trimws(parsed$data$name))))
})

testthat::test_that("validation persists row issues and detects malformed values and IDs", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Standards Validation", ion_modes = "negative")

  source <- tempfile(fileext = ".csv")
  data <- data.frame(
    name = c("", "Dopamine hydrochloride", "Citric acid"),
    cas_id = c("77-92-8", NA, NA),
    pubchem_cid = c("abc", NA, NA),
    inchikey = c("bad-key", NA, NA),
    purity_value = c("101", NA, "99"),
    concentration_value = c("not-a-number", "1", NA),
    concentration_unit = c(NA, NA, NA),
    preparation_date = c("2026-02-30", NA, NA),
    smiles = c(NA, "CN.C", NA),
    stringsAsFactors = FALSE
  )
  utils::write.csv(data, source, row.names = FALSE, na = "", quote = TRUE)
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "invalid.csv", import_mode = "new")
  summary <- validate_standard_import_batch(snapshot$root, batch$batch$batch_id[[1L]])

  testthat::expect_gt(summary$errors, 0L)
  testthat::expect_gt(summary$issue_warnings, 0L)
  testthat::expect_true(all(c(
    "required_name", "invalid_cas", "invalid_pubchem_cid", "invalid_inchikey", "invalid_purity",
    "invalid_concentration", "invalid_date", "multicomponent_smiles"
  ) %in% summary$issues$issue_code))
  testthat::expect_false("salt_or_solvate_name" %in% summary$issues$issue_code)
  testthat::expect_true(all(summary$rows$validation_status %in% c("error", "warning", "valid")))
  testthat::expect_false(is.na(summary$batch$validated_at[[1L]]))
})

testthat::test_that("cancelling a staged batch preserves formal data and records status", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Cancel Standards", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(name = "Caffeine"), source, row.names = FALSE, quote = TRUE)
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "cancel.csv")
  batch_id <- batch$batch$batch_id[[1L]]

  cancel_standard_import_batch(snapshot$root, batch_id)
  cancelled <- get_standard_import_batch(snapshot$root, batch_id)
  testthat::expect_identical(cancelled$batch$status[[1L]], "cancelled")
  testthat::expect_identical(nrow(cancelled$rows), 1L)
  reopened <- project_snapshot(snapshot$root)
  testthat::expect_identical(reopened$counts$compounds, 0)
  testthat::expect_identical(reopened$project$method_locked[[1L]], 0L)
  testthat::expect_error(validate_standard_import_batch(snapshot$root, batch_id), "cannot be re-validated")
})

testthat::test_that("file preview reports unknown and missing columns plus prior checksum", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Preview Standards", ion_modes = "positive")
  unknown <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(name = "Caffeine", custom_note = "x"), unknown, row.names = FALSE, quote = TRUE)
  testthat::expect_error(preview_standard_upload(snapshot$root, unknown, "unknown.csv"), "new template")

  missing <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(supplier = "Sigma"), missing, row.names = FALSE, quote = TRUE)
  testthat::expect_error(preview_standard_upload(snapshot$root, missing, "missing.csv"), "name")

  source <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(name = "Caffeine"), source, row.names = FALSE, quote = TRUE)
  first <- preview_standard_upload(snapshot$root, source, "preview.csv")
  testthat::expect_identical(nrow(first$previous_imports), 0L)
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "preview.csv")
  second <- preview_standard_upload(snapshot$root, source, "preview.csv")
  testthat::expect_identical(nrow(second$previous_imports), 1L)
  testthat::expect_identical(second$previous_imports$batch_id[[1L]], batch$batch$batch_id[[1L]])
})

testthat::test_that("Standards module renders project context and keeps RT out of upload", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Standards UI", ion_modes = c("positive", "negative"))

  suppressWarnings(
    shiny::testServer(
      mod_standards_server,
      args = list(current_project = shiny::reactive(snapshot)),
      {
        html <- gsub("&amp;", "&", paste(as.character(output$page_content), collapse = "\n"), fixed = TRUE)
        testthat::expect_match(html, "Compounds", fixed = TRUE)
        testthat::expect_false(grepl("existing_standard_id", html, fixed = TRUE))
        testthat::expect_match(html, "ESI+ / ESI-", fixed = TRUE)
        testthat::expect_match(html, "only name is required", fixed = TRUE)
        testthat::expect_match(html, "1 Import & Validate", fixed = TRUE)
        testthat::expect_false(grepl("2 Validate", html, fixed = TRUE))
      }
    )
  )
})

testthat::test_that("confirming an import batch auto-runs validation on the merged page", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Auto validate", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(name = "Caffeine"), source, row.names = FALSE, quote = TRUE)
  parsed <- preview_standard_upload(snapshot$root, source, "auto.csv")

  suppressWarnings(
    shiny::testServer(
      mod_standards_server,
      args = list(current_project = shiny::reactive(snapshot)),
      {
        session$setInputs(
          batch_name = "Auto batch",
          standards_file = data.frame(
            name = "auto.csv",
            size = file.info(source)$size,
            type = "text/csv",
            datapath = source,
            stringsAsFactors = FALSE
          )
        )
        session$flushReact()
        preview(parsed)
        session$setInputs(confirm_import = 1)
        session$flushReact()
        result <- current_batch()
        testthat::expect_false(is.null(result))
        testthat::expect_false(is.na(result$batch$validated_at[[1L]]))
        testthat::expect_identical(result$batch$name[[1L]], "Auto batch")
        html <- paste(as.character(output$validation_results), collapse = "\n")
        testthat::expect_false(grepl("Validation has not run", html, fixed = TRUE))
      }
    )
  )
})

testthat::test_that("validation issues have stable types, routes and duplicate groups", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Issue Routing", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(name = c("Caffeine", "Caffeine", "Dopamine hydrochloride")),
    source, row.names = FALSE, quote = TRUE
  )
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "duplicates.csv")
  summary <- validate_standard_import_batch(snapshot$root, batch$batch$batch_id[[1L]])
  issues <- summary$issues

  testthat::expect_true(all(c("issue_type", "duplicate_group_id", "routed_to", "action_status", "guidance") %in% names(issues)))
  testthat::expect_true(all(issues$routed_to[issues$issue_code == "name_only"] == "enrich"))
  testthat::expect_false("salt_or_solvate_name" %in% issues$issue_code)
  compound_group <- unique(issues$duplicate_group_id[issues$issue_code == "within_file_compound_duplicate"])
  testthat::expect_match(compound_group, "^CMP-DUP-[A-F0-9]{8}$")
  testthat::expect_true(all(issues$severity[issues$issue_code == "within_file_compound_duplicate"] == "error"))
  testthat::expect_true(all(issues$routed_to[issues$issue_code == "within_file_compound_duplicate"] == "validate"))
  testthat::expect_true(all(issues$action_status[issues$issue_code == "name_only"] == "routed"))
  testthat::expect_true(all(issues$action_status[issues$issue_code == "within_file_compound_duplicate"] == "pending"))
})

testthat::test_that("Validate can correct fields and soft-exclude then restore rows", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Issue Actions", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(name = c("", "Caffeine"), pubchem_cid = c("abc", "2519")),
    source, row.names = FALSE, quote = TRUE, na = ""
  )
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "actions.csv")
  batch_id <- batch$batch$batch_id[[1L]]
  first <- validate_standard_import_batch(snapshot$root, batch_id)
  row_id <- first$rows$import_row_id[first$rows$row_number == 1L]
  testthat::expect_gt(first$errors, 0L)

  update_standard_import_field(snapshot$root, batch_id, row_id, "name", "Citric acid")
  update_standard_import_field(snapshot$root, batch_id, row_id, "pubchem_cid", "311")
  corrected <- validate_standard_import_batch(snapshot$root, batch_id)
  testthat::expect_identical(corrected$errors, 0L)
  testthat::expect_identical(corrected$rows$name[corrected$rows$import_row_id == row_id], "Citric acid")

  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  provenance <- DBI::dbGetQuery(
    conn,
    "SELECT field_name, source FROM field_provenance fp JOIN standard_import_rows sir ON sir.id = fp.import_row_fk WHERE sir.import_row_id = ?",
    params = list(row_id)
  )
  DBI::dbDisconnect(conn)
  testthat::expect_true(all(c("name", "pubchem_cid") %in% provenance$field_name[provenance$source == "manual"]))

  set_standard_import_row_disposition(snapshot$root, batch_id, row_id, "excluded", "test exclude")
  excluded <- validate_standard_import_batch(snapshot$root, batch_id)
  testthat::expect_identical(excluded$excluded, 1L)
  testthat::expect_identical(excluded$total, 1L)
  testthat::expect_identical(excluded$rows$validation_disposition[excluded$rows$import_row_id == row_id], "excluded")

  set_standard_import_row_disposition(snapshot$root, batch_id, row_id, "included", "test restore")
  restored <- validate_standard_import_batch(snapshot$root, batch_id)
  testthat::expect_identical(restored$excluded, 0L)
  testthat::expect_identical(restored$total, 2L)
})

testthat::test_that("Enrich banner includes a Continue to Review action after the retry buttons", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Continue Review", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(name = "Caffeine"), source, row.names = FALSE, quote = TRUE)
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "continue.csv")
  batch_id <- batch$batch$batch_id[[1L]]
  validate_standard_import_batch(snapshot$root, batch_id)

  suppressWarnings(
    shiny::testServer(
      mod_standards_server,
      args = list(current_project = shiny::reactive(snapshot)),
      {
        session$setInputs(batch_to_resume = batch_id, resume_batch = 1)
        session$flushReact()
        html <- paste(as.character(output$enrichment_workspace), collapse = "\n")
        start_pos <- regexpr("start_enrichment", html, fixed = TRUE)[[1L]]
        retry_pos <- regexpr("retry_enrichment_failures", html, fixed = TRUE)[[1L]]
        classy_pos <- regexpr("retry_classyfire", html, fixed = TRUE)[[1L]]
        continue_pos <- regexpr("continue_to_review", html, fixed = TRUE)[[1L]]
        testthat::expect_true(start_pos > 0L)
        testthat::expect_true(retry_pos > start_pos)
        testthat::expect_true(classy_pos > retry_pos)
        testthat::expect_true(continue_pos > classy_pos)
        testthat::expect_match(html, "Continue to Review", fixed = TRUE)
      }
    )
  )
})

testthat::test_that("Validate UI exposes sortable issue workflow and routing guidance", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Validate UI", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(name = c("Caffeine", "Dopamine hydrochloride"), stringsAsFactors = FALSE), source, row.names = FALSE, na = "")
  batch <- create_standard_import_batch(snapshot$root, source)
  batch_id <- batch$batch$batch_id[[1L]]
  validate_standard_import_batch(snapshot$root, batch_id)

  suppressWarnings(
    shiny::testServer(
      mod_standards_server,
      args = list(current_project = shiny::reactive(snapshot)),
      {
        session$setInputs(batch_to_resume = batch_id, resume_batch = 1)
        session$flushReact()
        html <- paste(as.character(output$validation_results), collapse = "\n")
        testthat::expect_match(html, "Ready for metadata enrichment", fixed = TRUE)
        testthat::expect_match(html, "click any header (including Message) to sort", fixed = TRUE)
        testthat::expect_match(html, "validation_issues_dt", fixed = TRUE)
      }
    )
  )
})
