testthat::test_that("commit_standard_record returns a compound and leaves no active standard", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Relations", ion_modes = "positive")
  ids <- commit_standard_record(snapshot$root, "Caffeine", supplier = "Sigma")
  testthat::expect_match(ids$compound_id, "^CMP[0-9]{6}$")
  testthat::expect_true(is.null(ids$standard_id) || is.na(ids$standard_id))

  conn <- db_connect_project(snapshot$root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  n_std <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM standards WHERE deleted_at IS NULL")$n[[1L]]
  testthat::expect_equal(n_std, 0)
})

testthat::test_that("raw file paths must remain project-relative", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Raw paths", ion_modes = "positive")
  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()

  testthat::expect_error(
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO raw_files(raw_file_id, project_fk, original_file_name, stored_relative_path, file_size_bytes,",
        "checksum_sha256, ion_mode, imported_at, created_at, updated_at)",
        "VALUES ('RAW999999', 1, 'x.mzML', '/absolute/x.mzML', 1, 'abc', 'positive', ?, ?, ?)"
      ),
      params = list(now, now, now)
    ),
    "CHECK constraint"
  )
})

testthat::test_that("mzML imports are copied into the project and deduplicated", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Raw import", ion_modes = c("positive", "negative"))
  source_file <- tempfile(fileext = ".mzML")
  writeLines(c("<mzML>", "demo", "</mzML>"), source_file)

  imported <- import_raw_file(snapshot$root, source_file, "positive", sample_name = "QC-01")
  stored_path <- file.path(snapshot$root, imported$relative_path)
  testthat::expect_true(file.exists(stored_path))
  testthat::expect_match(imported$relative_path, "^raw/positive/RAW[0-9]{6}__")
  testthat::expect_identical(
    digest::digest(file = stored_path, algo = "sha256"),
    digest::digest(file = source_file, algo = "sha256")
  )
  testthat::expect_error(import_raw_file(snapshot$root, source_file, "positive"), "already imported")
})
