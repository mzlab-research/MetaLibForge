schema_dir_through <- function(max_version) {
  schema_root <- file.path(getOption("mlb.app_root"), "inst", "schema")
  dest <- tempfile("mlb-schema-")
  dir.create(dest)
  src <- list.files(schema_root, pattern = "^[0-9]{3}_.+\\.sql$", full.names = TRUE)
  versions <- as.integer(substr(basename(src), 1L, 3L))
  copied <- file.copy(src[versions <= max_version], dest)
  testthat::expect_true(all(copied))
  dest
}

testthat::test_that("migration 018 copies earliest standard onto compound and locks on compound insert", {
  dir_017 <- schema_dir_through(17L)
  on.exit(unlink(dir_017, recursive = TRUE, force = TRUE), add = TRUE)
  workdir <- tempfile("mlb-018-upgrade-")
  dir.create(workdir)
  on.exit(unlink(workdir, recursive = TRUE, force = TRUE), add = TRUE)
  db_path <- file.path(workdir, "project.sqlite")
  initialize_database(db_path, schema_dir = dir_017)

  conn <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbExecute(conn, "PRAGMA foreign_keys = ON")
  now <- utc_now()
  DBI::dbExecute(
    conn,
    "INSERT INTO projects(id, project_id, name, created_at, updated_at) VALUES (1, 'PRJTEST018', 'Upgrade 018', ?, ?)",
    params = list(now, now)
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO method_configs(project_fk, version_number, status, created_at, updated_at) VALUES (1, 1, 'active', ?, ?)",
    params = list(now, now)
  )
  DBI::dbExecute(
    conn,
    "INSERT INTO compounds(compound_id, project_fk, preferred_name, created_at, updated_at) VALUES ('CMP000001', 1, 'Copied Compound', ?, ?)",
    params = list(now, now)
  )
  compound_fk <- DBI::dbGetQuery(conn, "SELECT id FROM compounds WHERE compound_id = 'CMP000001'")$id[[1L]]
  DBI::dbExecute(conn, "DROP TRIGGER IF EXISTS trg_standard_commit_locks_method")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO standards(standard_id, compound_fk, purchase_name, supplier, purity_value, purity_unit,",
      "storage_condition, notes, committed_at, created_at, updated_at)",
      "VALUES ('STD000001', ?, 'Copied Compound', 'Sigma', 99.5, '%', '2-8 C', 'keep dry', ?, ?, ?)"
    ),
    params = list(compound_fk, now, now, now)
  )
  standard_fk <- DBI::dbGetQuery(conn, "SELECT id FROM standards WHERE standard_id = 'STD000001'")$id[[1L]]
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO standard_solutions(solution_id, standard_fk, solution_name, concentration_value,",
      "concentration_unit, solvent, preparation_date, storage_condition, created_at, updated_at)",
      "VALUES ('SOL000001', ?, 'stock', 1, 'mg/mL', 'Methanol', '2026-08-01', '-20 C', ?, ?)"
    ),
    params = list(standard_fk, now, now)
  )
  DBI::dbExecute(
    conn,
    paste(
      "CREATE TRIGGER trg_standard_commit_locks_method",
      "AFTER INSERT ON standards",
      "WHEN NEW.deleted_at IS NULL",
      "  AND EXISTS (SELECT 1 FROM projects WHERE id = 1 AND method_locked = 0)",
      "BEGIN",
      "  UPDATE projects",
      "  SET method_locked = 1,",
      "      method_locked_at = COALESCE(method_locked_at, NEW.committed_at),",
      "      updated_at = NEW.committed_at",
      "  WHERE id = 1;",
      "",
      "  INSERT INTO audit_events(",
      "    project_fk, event_type, entity_type, entity_public_id, actor, details_json, created_at",
      "  ) VALUES (",
      "    1, 'method_locked', 'standard', NEW.standard_id, 'system',",
      "    '{\"reason\":\"first_standard_committed\"}', NEW.committed_at",
      "  );",
      "END;"
    )
  )
  DBI::dbDisconnect(conn)

  conn <- DBI::dbConnect(RSQLite::SQLite(), dbname = db_path)
  DBI::dbExecute(conn, "PRAGMA foreign_keys = ON")
  apply_migrations(conn, schema_dir = file.path(getOption("mlb.app_root"), "inst", "schema"))
  compound <- DBI::dbGetQuery(conn, "SELECT supplier, purity_value, standard_storage_condition, notes, solution_name, concentration_value, solvent, solution_storage_condition FROM compounds WHERE compound_id = 'CMP000001'")
  testthat::expect_identical(compound$supplier[[1L]], "Sigma")
  testthat::expect_equal(compound$purity_value[[1L]], 99.5)
  testthat::expect_identical(compound$standard_storage_condition[[1L]], "2-8 C")
  testthat::expect_identical(compound$notes[[1L]], "keep dry")
  testthat::expect_identical(compound$solution_name[[1L]], "stock")
  testthat::expect_equal(compound$concentration_value[[1L]], 1)
  testthat::expect_identical(compound$solvent[[1L]], "Methanol")
  testthat::expect_identical(compound$solution_storage_condition[[1L]], "-20 C")
  testthat::expect_true(all(!is.na(DBI::dbGetQuery(conn, "SELECT deleted_at FROM standards")$deleted_at)))
  testthat::expect_true(all(!is.na(DBI::dbGetQuery(conn, "SELECT deleted_at FROM standard_solutions")$deleted_at)))
  triggers <- DBI::dbGetQuery(conn, "SELECT name FROM sqlite_master WHERE type = 'trigger'")$name
  testthat::expect_true("trg_compound_commit_locks_method" %in% triggers)
  testthat::expect_false("trg_standard_commit_locks_method" %in% triggers)

  DBI::dbExecute(
    conn,
    "INSERT INTO compounds(compound_id, project_fk, preferred_name, created_at, updated_at) VALUES ('CMP000002', 1, 'Lock Compound', ?, ?)",
    params = list(now, now)
  )
  locked <- DBI::dbGetQuery(conn, "SELECT method_locked FROM projects WHERE id = 1")$method_locked[[1L]]
  testthat::expect_identical(as.integer(locked), 1L)
  audit <- DBI::dbGetQuery(conn, "SELECT entity_type, entity_public_id, details_json FROM audit_events WHERE event_type = 'method_locked' ORDER BY id DESC LIMIT 1")
  testthat::expect_identical(audit$entity_type[[1L]], "compound")
  testthat::expect_identical(audit$entity_public_id[[1L]], "CMP000002")
  testthat::expect_match(audit$details_json[[1L]], "first_compound_committed", fixed = TRUE)
  DBI::dbDisconnect(conn)
})

compound_template_fields <- function() {
  c(
    "name", "metabolite_type", "molecular_formula", "exact_mass", "reference_rt_min",
    "supplier", "cas_id", "pubchem_cid", "inchikey", "smiles", "hmdb_id", "kegg_id",
    "chebi_id", "lipidmaps_id", "purity_value", "purity_unit", "standard_storage_condition",
    "solution_name", "concentration_value", "concentration_unit", "solvent",
    "preparation_date", "solution_storage_condition", "notes"
  )
}

testthat::test_that("new 24-column template previews and old extra columns are rejected", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Template flatten", ion_modes = "positive")
  ok <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(name = "Caffeine", supplier = "Sigma"), ok, row.names = FALSE, quote = TRUE)
  parsed <- preview_standard_upload(snapshot$root, ok, "ok.csv")
  testthat::expect_identical(parsed$data$name[[1L]], "Caffeine")
  testthat::expect_true("name" %in% names(parsed$data))
  testthat::expect_false("existing_compound_id" %in% names(parsed$data))

  old <- tempfile(fileext = ".csv")
  utils::write.csv(
    data.frame(name = "Caffeine", existing_compound_id = "CMP000001"),
    old, row.names = FALSE, quote = TRUE
  )
  testthat::expect_error(
    preview_standard_upload(snapshot$root, old, "old.csv"),
    "new template"
  )
  testthat::expect_error(
    create_standard_import_batch(snapshot$root, old, source_file_name = "old.csv"),
    "new template"
  )

  missing <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(supplier = "Sigma"), missing, row.names = FALSE, quote = TRUE)
  testthat::expect_error(preview_standard_upload(snapshot$root, missing, "missing.csv"), "name")
})

testthat::test_that("blank name, within-file same name, and existing name block commit", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Validate names", ion_modes = "positive")
  commit_standard_record(snapshot$root, "Caffeine")

  source <- tempfile(fileext = ".csv")
  # read.table drops a quoted empty field as a blank line; whitespace is blank after trim.
  utils::write.csv(
    data.frame(name = c(" ", "Caffeine", "Theobromine", "Theobromine")),
    source, row.names = FALSE, quote = TRUE
  )
  testthat::expect_error(
    create_standard_import_batch(snapshot$root, source, source_file_name = "names.csv"),
    NA
  )
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "names.csv")
  summary <- validate_standard_import_batch(snapshot$root, batch$batch$batch_id[[1L]])
  testthat::expect_true(all(c(
    "required_name", "within_file_compound_duplicate", "existing_compound_name_duplicate"
  ) %in% summary$issues$issue_code))
  testthat::expect_true(all(summary$issues$severity[summary$issues$issue_code == "within_file_compound_duplicate"] == "error"))
  testthat::expect_gt(summary$errors, 0L)
})

testthat::test_that("names that differ only by case are not duplicates", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Case names", ion_modes = "positive")
  source <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(name = c("Caffeine", "caffeine")), source, row.names = FALSE, quote = TRUE)
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "case.csv")
  summary <- validate_standard_import_batch(snapshot$root, batch$batch$batch_id[[1L]])
  testthat::expect_false("within_file_compound_duplicate" %in% summary$issues$issue_code)
})

testthat::test_that("commit_standard_record inserts a compound only and locks the method", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Commit flatten", ion_modes = "positive")
  ids <- commit_standard_record(
    snapshot$root, "Caffeine",
    supplier = "Sigma", purity_value = 99.5, standard_storage_condition = "2-8 C",
    solution_name = "stock", concentration_value = 1, concentration_unit = "mg/mL",
    solvent = "Methanol"
  )
  testthat::expect_match(ids$compound_id, "^CMP[0-9]{6}$")
  testthat::expect_true(is.null(ids$standard_id) || is.na(ids$standard_id))
  locked <- project_snapshot(snapshot$root)
  testthat::expect_identical(locked$project$method_locked[[1L]], 1L)
  testthat::expect_equal(locked$counts$compounds, 1)
  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  n_std <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM standards WHERE deleted_at IS NULL")$n[[1L]]
  testthat::expect_identical(n_std, 0L)
  row <- DBI::dbGetQuery(conn, "SELECT supplier, purity_value, solvent FROM compounds WHERE compound_id = ?", params = list(ids$compound_id))
  testthat::expect_identical(row$supplier[[1L]], "Sigma")
  testthat::expect_equal(row$purity_value[[1L]], 99.5)
  testthat::expect_identical(row$solvent[[1L]], "Methanol")
  testthat::expect_error(commit_standard_record(snapshot$root, "Caffeine"), "already exists in the project")
})

testthat::test_that("Compounds workspace HTML uses the 24-column template and lists committed compounds", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Compounds UI", ion_modes = "positive")
  commit_standard_record(snapshot$root, "Caffeine", supplier = "Sigma")
  snapshot <- project_snapshot(snapshot$root)
  html <- paste(as.character(standards_workspace_ui(function(id) paste0("std-", id), snapshot)), collapse = "\n")
  testthat::expect_match(html, "Compounds", fixed = TRUE)
  testthat::expect_false(grepl("existing_standard_id", html, fixed = TRUE))
  testthat::expect_match(html, "name", fixed = TRUE)
  testthat::expect_match(html, "molecular_formula", fixed = TRUE)
  testthat::expect_match(html, "solution_storage_condition", fixed = TRUE)
  testthat::expect_match(html, "compound template", perl = TRUE)
  listed <- list_project_compounds(snapshot$root)
  testthat::expect_identical(listed$preferred_name[[1L]], "Caffeine")
  testthat::expect_error(
    update_project_compound(snapshot$root, listed$compound_id[[1L]], list(preferred_name = "Caffeine")),
    NA
  )
  commit_standard_record(snapshot$root, "Theobromine")
  testthat::expect_error(
    update_project_compound(snapshot$root, listed$compound_id[[1L]], list(preferred_name = "Theobromine")),
    "already exists in the project"
  )
})

testthat::test_that("Compounds workspace merges Import and Validate into one step", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Import Validate merge", ion_modes = "positive")
  html <- gsub("&amp;", "&", paste(as.character(standards_workspace_ui(function(id) paste0("std-", id), snapshot)), collapse = "\n"), fixed = TRUE)
  testthat::expect_match(html, "1 Import & Validate", fixed = TRUE)
  testthat::expect_false(grepl("2 Validate", html, fixed = TRUE))
  testthat::expect_match(html, "2 Enrich", fixed = TRUE)
  testthat::expect_match(html, "3 Review & Deduplicate", fixed = TRUE)
  testthat::expect_match(html, "4 Commit", fixed = TRUE)
  testthat::expect_false(grepl("5 Commit", html, fixed = TRUE))
  testthat::expect_match(html, "persisted_batch_summary", fixed = TRUE)
  testthat::expect_match(html, "validation_results", fixed = TRUE)
})
