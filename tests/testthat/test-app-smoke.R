testthat::test_that("Shiny app UI and server load", {
  testthat::expect_s3_class(app_ui(), "bslib_page")
  testthat::expect_true(is.function(app_server))
  testthat::expect_s3_class(mod_projects_ui("projects-test"), "shiny.tag")
  testthat::expect_s3_class(mod_standards_ui("standards-test"), "shiny.tag")
  testthat::expect_s3_class(mod_raw_files_ui("raw-files-test"), "shiny.tag")
  testthat::expect_s3_class(mod_eic_review_ui("eic-review-test"), "shiny.tag")
  testthat::expect_s3_class(mod_ms2_processing_ui("ms2-processing-test"), "shiny.tag")
  testthat::expect_s3_class(mod_rt_processing_ui("rt-processing-test"), "shiny.tag")
  testthat::expect_s3_class(mod_library_ui("library-test"), "shiny.tag")
  testthat::expect_false("mod_ion_targets_ui" %in% ls(.GlobalEnv))
  html <- htmltools::renderTags(app_ui())$html
  testthat::expect_match(html, "metaLibForge", fixed = TRUE)
  testthat::expect_false(grepl("Metabolite Library Builder", html, fixed = TRUE))
  desc <- read.dcf(file.path(project_test_root, "DESCRIPTION"))
  testthat::expect_identical(unname(desc[1L, "Package"]), "metaLibForge")
  imports <- trimws(strsplit(desc[1L, "Imports"], ",")[[1L]])
  testthat::expect_true("RMassBank" %in% imports)
  testthat::expect_match(html, 'data-value="Compounds"', fixed = TRUE)
  testthat::expect_false(grepl('data-value="Standards"', html, fixed = TRUE))
  testthat::expect_false(grepl('data-value="Ion Targets"', html, fixed = TRUE))
  testthat::expect_match(html, 'data-value="RT Processing"', fixed = TRUE)
  testthat::expect_lt(
    regexpr('data-value="MS1 EIC Review"', html, fixed = TRUE)[[1L]],
    regexpr('data-value="RT Processing"', html, fixed = TRUE)[[1L]]
  )
  testthat::expect_lt(
    regexpr('data-value="RT Processing"', html, fixed = TRUE)[[1L]],
    regexpr('data-value="MS2 Processing"', html, fixed = TRUE)[[1L]]
  )
  testthat::expect_lt(
    regexpr('data-value="MS2 Processing"', html, fixed = TRUE)[[1L]],
    regexpr('data-value="Library"', html, fixed = TRUE)[[1L]]
  )
  readme <- paste(readLines(file.path(project_test_root, "README.md"), warn = FALSE), collapse = "\n")
  testthat::expect_match(readme, "RT Processing", fixed = TRUE)
  testthat::expect_true(grepl("import batch|experimental batch", readme))
  testthat::expect_match(readme, "Adducts")
  testthat::expect_match(html, "Reading or updating page data, please wait…", fixed = TRUE)
  testthat::expect_match(html, "This step can take a long time. Please wait.", fixed = TRUE)
})
