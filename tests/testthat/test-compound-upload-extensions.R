compound_upload_extension_fields <- function() {
  c(
    "name", "metabolite_type", "molecular_formula", "exact_mass", "reference_rt_min",
    "supplier", "cas_id", "pubchem_cid", "inchikey", "smiles", "hmdb_id", "kegg_id",
    "chebi_id", "lipidmaps_id", "purity_value", "purity_unit", "standard_storage_condition",
    "solution_name", "concentration_value", "concentration_unit", "solvent",
    "preparation_date", "solution_storage_condition", "notes"
  )
}

write_upload_csv <- function(...) {
  source <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(..., stringsAsFactors = FALSE), source, row.names = FALSE, quote = TRUE, na = "")
  source
}

testthat::test_that("upload template includes metabolite type, exact mass and reference RT", {
  testthat::expect_identical(standards_template_fields(), compound_upload_extension_fields())
  testthat::expect_true(all(c("exact_mass", "metabolite_type", "reference_rt_min") %in% standards_template_fields()))

  parent <- new_test_parent()
  snapshot <- create_project(parent, "Upload extensions", ion_modes = "positive")
  source <- write_upload_csv(
    name = "Caffeine",
    metabolite_type = "reference standards",
    exact_mass = "194.080376",
    reference_rt_min = "6.12"
  )
  parsed <- preview_standard_upload(snapshot$root, source, "ok.csv")
  testthat::expect_identical(parsed$data$metabolite_type[[1L]], "reference standards")
  testthat::expect_identical(parsed$data$exact_mass[[1L]], "194.080376")
  testthat::expect_identical(parsed$data$reference_rt_min[[1L]], "6.12")
})

testthat::test_that("validate exact mass, metabolite type and reference RT rules", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Upload validation", ion_modes = "positive")
  source <- write_upload_csv(
    name = c("Bad mass", "Bad type", "Missing RT", "Ordinary"),
    metabolite_type = c("standards", "unknown", "reference standards", "standards"),
    exact_mass = c("not-a-number", "194.08", "194.08", "194.08"),
    reference_rt_min = c(NA, "6.1", NA, NA)
  )
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "validate.csv")
  summary <- validate_standard_import_batch(snapshot$root, batch$batch$batch_id[[1L]])
  testthat::expect_true(all(c(
    "invalid_exact_mass", "invalid_metabolite_type", "missing_reference_rt"
  ) %in% summary$issues$issue_code))
  testthat::expect_false("Ordinary" %in% summary$issues$field_value[summary$issues$issue_code == "missing_reference_rt"])
})

testthat::test_that("existing reference standards are not reported as name duplicates", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Reference skip duplicate", ion_modes = "positive")
  commit_standard_record(snapshot$root, "Caffeine")
  commit_standard_record(snapshot$root, "Theobromine")
  source <- write_upload_csv(
    name = c("Caffeine", "Theobromine"),
    metabolite_type = c("reference standards", "standards"),
    reference_rt_min = c("6.12", NA)
  )
  batch <- create_standard_import_batch(snapshot$root, source, source_file_name = "ref.csv")
  summary <- validate_standard_import_batch(snapshot$root, batch$batch$batch_id[[1L]])
  duplicate <- summary$issues[summary$issues$issue_code == "existing_compound_name_duplicate", , drop = FALSE]
  testthat::expect_false("Caffeine" %in% duplicate$field_value)
  testthat::expect_true("Theobromine" %in% duplicate$field_value)
})

testthat::test_that("manual review candidate copies uploaded exact mass", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Manual mass", ion_modes = "positive")
  source <- write_upload_csv(name = "Mass only", exact_mass = "194.080376")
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
  start_standard_review(snapshot$root, batch_id)
  created <- create_manual_review_candidate(snapshot$root, batch_id, rows$import_row_id[[1L]])
  candidate <- created$candidates[created$candidates$selected == 1L, , drop = FALSE]
  testthat::expect_equal(as.numeric(candidate$monoisotopic_mass[[1L]]), 194.080376)
})

