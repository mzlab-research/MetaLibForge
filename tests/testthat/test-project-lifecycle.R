testthat::test_that("new projects create a portable directory and complete database", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "HILIC Demo", "portable project", ion_modes = c("positive", "negative"))

  testthat::expect_true(file.exists(file.path(snapshot$root, "project.yml")))
  testthat::expect_true(file.exists(file.path(snapshot$root, "project.sqlite")))
  testthat::expect_true(all(dir.exists(file.path(snapshot$root, project_required_directories()))))
  testthat::expect_setequal(snapshot$ion_modes, c("positive", "negative"))
  testthat::expect_identical(snapshot$counts$compounds, 0)

  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  tables <- DBI::dbListTables(conn)
  testthat::expect_true(all(c(
    "projects", "method_configs", "acquisition_modes", "lc_gradient_steps", "ms_methods",
    "import_batches", "compounds", "standards", "standard_solutions", "reference_retention_times", "ion_targets",
    "raw_files", "eic_results", "ms2_spectra", "library_versions", "audit_events", "id_sequences"
  ) %in% tables))
})

testthat::test_that("migrations are idempotent", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Migration Demo", ion_modes = "positive")
  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  testthat::expect_no_error(apply_migrations(conn))
  testthat::expect_no_error(apply_migrations(conn))
  applied <- DBI::dbGetQuery(conn, "SELECT version, COUNT(*) AS n FROM schema_migrations GROUP BY version")
  testthat::expect_true(all(applied$n == 1L))
  testthat::expect_setequal(applied$version, 1:23)
})

testthat::test_that("list_available_projects lists valid projects and skips broken folders", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Listed Demo", ion_modes = "positive")
  testthat::expect_identical(snapshot$manifest$format, "metaLibForge-project")
  legacy <- create_project(parent, "Legacy Demo", ion_modes = "positive")
  legacy_yml <- yaml::read_yaml(file.path(legacy$root, "project.yml"))
  legacy_yml$format <- "metabolite-library-builder-project"
  yaml::write_yaml(legacy_yml, file.path(legacy$root, "project.yml"))
  dir.create(file.path(parent, "empty-junk"))
  ghost <- file.path(parent, "yml-only")
  dir.create(ghost)
  yaml::write_yaml(
    list(
      format = "metaLibForge-project",
      format_version = 1L,
      project_id = "ghost",
      database = "project.sqlite",
      name = "Ghost"
    ),
    file.path(ghost, "project.yml")
  )

  listed <- list_available_projects(parent)
  testthat::expect_equal(nrow(listed), 2L)
  testthat::expect_setequal(listed$name, c("Listed Demo", "Legacy Demo"))
  testthat::expect_true(snapshot$root %in% listed$path)
  testthat::expect_identical(default_projects_directory(), file.path(app_data_directory(), "projects"))
})

testthat::test_that("Projects UI opens from the default directory instead of a pasted path", {
  html <- htmltools::renderTags(mod_projects_ui("projects-test"))$html
  testthat::expect_false(grepl('id="projects-test-open_path"', html, fixed = TRUE))
  testthat::expect_false(grepl('id="projects-test-new_parent"', html, fixed = TRUE))
  testthat::expect_false(grepl("project save location", html, fixed = TRUE))
  testthat::expect_match(html, "Existing projects", fixed = TRUE)
  testthat::expect_match(html, "projects-test-available_projects", fixed = TRUE)
})

testthat::test_that("projects remain openable after moving the root directory", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Move Me", ion_modes = "negative")
  moved_parent <- new_test_parent()
  moved_root <- file.path(moved_parent, basename(snapshot$root))
  testthat::expect_true(file.rename(snapshot$root, moved_root))

  reopened <- open_project(moved_root)
  testthat::expect_identical(reopened$project$project_id[[1L]], snapshot$project$project_id[[1L]])
  testthat::expect_identical(reopened$ion_modes, "negative")
})

testthat::test_that("project metadata remains editable after method lock", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Metadata Demo", ion_modes = "positive")
  commit_standard_record(snapshot$root, "Caffeine")

  updated <- update_project_metadata(snapshot$root, "Renamed Project", "description changed", "P-001")
  testthat::expect_identical(updated$project$name[[1L]], "Renamed Project")
  testthat::expect_identical(updated$project$project_code[[1L]], "P-001")
  testthat::expect_identical(updated$manifest$name, "Renamed Project")
})
