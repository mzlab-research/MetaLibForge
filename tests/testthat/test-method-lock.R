testthat::test_that("method is editable before any committed compound", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Editable", ion_modes = c("positive", "negative"))
  gradient <- data.frame(
    time_min = c(0, 2, 12),
    mobile_phase_a_percent = c(95, 95, 5),
    mobile_phase_b_percent = c(5, 5, 95),
    flow_rate_ml_min = c(0.3, 0.3, 0.3)
  )
  updated <- save_method_configuration(
    snapshot$root,
    method = list(column_name = "BEH Amide", flow_rate_ml_min = 0.3),
    ion_modes = c("positive", "negative"),
    gradient = gradient,
    ms_methods = list(
      positive = list(instrument_model = "Q Exactive", ms1_min_mz = 70, ms1_max_mz = 1000),
      negative = list(instrument_model = "Q Exactive", ms1_min_mz = 70, ms1_max_mz = 1000)
    )
  )

  testthat::expect_identical(updated$method$column_name[[1L]], "BEH Amide")
  testthat::expect_equal(updated$gradient$time_min, c(0, 2, 12))
  testthat::expect_setequal(names(updated$ms_methods), c("negative", "positive"))
  testthat::expect_identical(updated$project$method_locked[[1L]], 0L)
})

testthat::test_that("staged batches do not lock a method", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Staged", ion_modes = "positive")
  batch_id <- create_staged_import_batch(snapshot$root)

  testthat::expect_match(batch_id, "^BAT[0-9]{6}$")
  testthat::expect_no_error(save_method_configuration(
    snapshot$root,
    method = list(column_name = "Still editable"),
    ion_modes = "positive"
  ))
  testthat::expect_identical(project_snapshot(snapshot$root)$project$method_locked[[1L]], 0L)
})

testthat::test_that("first committed compound locks service and database method edits", {
  parent <- new_test_parent()
  snapshot <- create_project(parent, "Locked", ion_modes = c("positive", "negative"))
  ids <- commit_standard_record(snapshot$root, "Caffeine", supplier = "Demo supplier", purity_value = 99.5)
  locked <- project_snapshot(snapshot$root)

  testthat::expect_match(ids$compound_id, "^CMP[0-9]{6}$")
  testthat::expect_identical(locked$project$method_locked[[1L]], 1L)
  testthat::expect_false(is.na(locked$project$method_locked_at[[1L]]))
  testthat::expect_error(
    save_method_configuration(snapshot$root, list(column_name = "Blocked"), "positive"),
    "critical method fields are locked"
  )

  conn <- db_connect_project(snapshot$root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  method_id <- db_get_active_method(conn)$id[[1L]]
  testthat::expect_error(
    DBI::dbExecute(conn, "UPDATE method_configs SET column_name = 'Bypass' WHERE id = ?", params = list(method_id)),
    "Method configuration is locked"
  )
  testthat::expect_error(
    DBI::dbExecute(conn, "DELETE FROM acquisition_modes WHERE method_config_fk = ?", params = list(method_id)),
    "Method configuration is locked"
  )
  testthat::expect_error(
    DBI::dbExecute(conn, "UPDATE projects SET method_locked = 0 WHERE id = 1"),
    "Method lock cannot be removed"
  )
  audit_count <- DBI::dbGetQuery(conn, "SELECT COUNT(*) AS n FROM audit_events WHERE event_type = 'method_locked'")$n[[1L]]
  testthat::expect_identical(audit_count, 1L)
})

testthat::test_that("gradient validation rejects invalid programs", {
  invalid_sum <- data.frame(
    time_min = c(0, 1),
    mobile_phase_a_percent = c(95, 20),
    mobile_phase_b_percent = c(5, 70),
    flow_rate_ml_min = c(0.3, 0.3)
  )
  testthat::expect_error(validate_gradient(invalid_sum), "must equal 100")

  invalid_order <- transform(invalid_sum, time_min = c(2, 1), mobile_phase_b_percent = c(5, 80))
  testthat::expect_error(validate_gradient(invalid_order), "increasing order")
})

testthat::test_that("method stores adducts and shared LC and locks them", {
  snapshot <- create_project(new_test_parent(), "Adduct method", ion_modes = c("positive", "negative"))
  testthat::expect_equal(snapshot$method$lc_shared_across_ion_modes[[1L]], 0)
  testthat::expect_equal(method_adducts(snapshot$ms_methods$positive), "[M+H]+")
  testthat::expect_equal(method_adducts(snapshot$ms_methods$negative), "[M-H]-")
  gradient <- data.frame(
    time_min = c(0, 10), mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95), flow_rate_ml_min = c(0.3, 0.3)
  )
  saved <- save_method_configuration(
    snapshot$root,
    list(column_name = "Test", mobile_phase_a = "Water", mobile_phase_b = "ACN",
         runtime_min = 10, lc_shared_across_ion_modes = 1),
    c("positive", "negative"),
    gradient,
    list(
      positive = list(instrument_model = "MS", acquisition_type = "DDA", adducts = c("[M+H]+", "[M+Na]+")),
      negative = list(instrument_model = "MS", acquisition_type = "DDA", adducts = "[M-H]-")
    )
  )
  testthat::expect_equal(saved$method$lc_shared_across_ion_modes[[1L]], 1)
  testthat::expect_equal(method_adducts(saved$ms_methods$positive), c("[M+H]+", "[M+Na]+"))
  testthat::expect_equal(method_adducts(saved$ms_methods$negative), "[M-H]-")
  testthat::expect_error(
    save_method_configuration(
      snapshot$root,
      list(column_name = "Test", lc_shared_across_ion_modes = 1),
      "positive", gradient,
      list(positive = list(adducts = character()))
    ),
    "at least one adduct"
  )
  commit_standard_record(snapshot$root, "Lock Compound")
  testthat::expect_error(
    save_method_configuration(
      snapshot$root,
      list(column_name = "Test", lc_shared_across_ion_modes = 0),
      c("positive", "negative"), gradient,
      list(
        positive = list(adducts = "[M+H]+"),
        negative = list(adducts = "[M-H]-")
      )
    ),
    "locked"
  )
})

testthat::test_that("method_adducts accepts a single adduct name or JSON array", {
  testthat::expect_equal(method_adducts(default_ms_method("positive")), "[M+H]+")
  testthat::expect_equal(method_adducts(list(adducts = "[M+H]+")), "[M+H]+")
  testthat::expect_equal(method_adducts(list(adducts = c("[M+H]+", "[M+Na]+"))), c("[M+H]+", "[M+Na]+"))
  testthat::expect_equal(
    method_adducts(data.frame(adducts_json = '["[M+H]+","[M+Na]+"]', stringsAsFactors = FALSE)),
    c("[M+H]+", "[M+Na]+")
  )
  testthat::expect_equal(validate_method_adducts("positive", " [M+H]+ "), "[M+H]+")
})

testthat::test_that("LC methods can differ by ion mode and copy without adducts", {
  snapshot <- create_project(new_test_parent(), "Split LC", ion_modes = c("positive", "negative"))
  pos_gradient <- data.frame(
    time_min = c(0, 17), mobile_phase_a_percent = c(99, 20),
    mobile_phase_b_percent = c(1, 80), flow_rate_ml_min = c(0.4, 0.4)
  )
  neg_gradient <- data.frame(
    time_min = c(0, 12), mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95), flow_rate_ml_min = c(0.3, 0.3)
  )
  saved <- save_method_configuration(
    snapshot$root,
    list(lc_shared_across_ion_modes = 0),
    c("positive", "negative"),
    pos_gradient,
    list(
      positive = list(instrument_model = "Q Exactive", acquisition_type = "DDA", ms1_min_mz = 70, ms1_max_mz = 1000),
      negative = list(instrument_model = "Q Exactive", acquisition_type = "DDA", ms1_min_mz = 70, ms1_max_mz = 1000)
    ),
    lc_methods = list(
      positive = list(column_name = "ZORBAX SB-Aq", mobile_phase_a = "0.06% acetic acid in water",
                      mobile_phase_b = "0.06% acetic acid in methanol", runtime_min = 17),
      negative = list(column_name = "HILIC", mobile_phase_a = "Water", mobile_phase_b = "ACN", runtime_min = 12)
    ),
    gradients = list(positive = pos_gradient, negative = neg_gradient)
  )
  testthat::expect_identical(saved$lc_methods$positive$column_name[[1L]], "ZORBAX SB-Aq")
  testthat::expect_identical(saved$lc_methods$negative$column_name[[1L]], "HILIC")
  testthat::expect_equal(saved$gradients$positive$time_min, c(0, 17))
  testthat::expect_equal(saved$gradients$negative$time_min, c(0, 12))
  testthat::expect_identical(saved$method$column_name[[1L]], "ZORBAX SB-Aq")

  copied <- copy_polarity_method(saved$lc_methods, "positive", "negative")
  testthat::expect_identical(copied$negative$column_name[[1L]], "ZORBAX SB-Aq")
  ms <- saved$ms_methods
  ms$positive$instrument_model <- "Orbitrap"
  ms$negative$instrument_model <- "Old"
  copied_ms <- copy_polarity_method(ms, "positive", "negative", fields = ms_polarity_copy_fields())
  testthat::expect_identical(copied_ms$negative$instrument_model[[1L]], "Orbitrap")
  testthat::expect_false("adducts" %in% ms_polarity_copy_fields())
})

testthat::test_that("saving a shared LC still fills both ion modes", {
  snapshot <- create_project(new_test_parent(), "Shared LC fill", ion_modes = c("positive", "negative"))
  gradient <- data.frame(
    time_min = c(0, 10), mobile_phase_a_percent = c(95, 5),
    mobile_phase_b_percent = c(5, 95), flow_rate_ml_min = c(0.3, 0.3)
  )
  saved <- save_method_configuration(
    snapshot$root,
    list(column_name = "BEH Amide", mobile_phase_a = "Water", mobile_phase_b = "ACN", runtime_min = 10),
    c("positive", "negative"),
    gradient,
    list(
      positive = list(instrument_model = "MS", acquisition_type = "DDA", ms1_min_mz = 70, ms1_max_mz = 1000),
      negative = list(instrument_model = "MS", acquisition_type = "DDA", ms1_min_mz = 70, ms1_max_mz = 1000)
    )
  )
  testthat::expect_identical(saved$lc_methods$positive$column_name[[1L]], "BEH Amide")
  testthat::expect_identical(saved$lc_methods$negative$column_name[[1L]], "BEH Amide")
  testthat::expect_equal(saved$gradients$negative$time_min, c(0, 10))
})

testthat::test_that("LC and MS method forms have a same-for-both-polarities button", {
  snapshot <- create_project(new_test_parent(), "Copy polarity UI", ion_modes = c("positive", "negative"))
  html <- htmltools::renderTags(project_workspace_ui(function(id) paste0("proj-", id), snapshot))$html
  testthat::expect_match(html, "copy_lc_to_other_polarity", fixed = TRUE)
  testthat::expect_match(html, "copy_ms_to_other_polarity", fixed = TRUE)
  testthat::expect_match(html, "Same for both polarities", fixed = TRUE)
  testthat::expect_match(html, "positive_column_name", fixed = TRUE)
  testthat::expect_match(html, "negative_column_name", fixed = TRUE)
  testthat::expect_match(html, "positive_gradient_text", fixed = TRUE)
  testthat::expect_match(html, "lc_shared_across_ion_modes", fixed = TRUE)
})
