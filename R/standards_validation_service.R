standard_issue_catalog <- function() {
  data.frame(
    issue_code = c(
      "required_name", "placeholder_value", "invalid_inchikey", "invalid_cas", "invalid_pubchem_cid",
      "invalid_purity", "invalid_concentration", "missing_concentration_unit", "missing_concentration_value",
      "invalid_date", "name_only", "multicomponent_smiles",
      "within_file_compound_duplicate", "existing_compound_name_duplicate", "missing_required_column",
      "invalid_exact_mass", "invalid_metabolite_type", "missing_reference_rt", "invalid_reference_rt"
    ),
    issue_type = c(
      "Missing required name", "Non-standard missing value", "Invalid InChIKey format", "Invalid CAS", "Invalid PubChem CID",
      "Invalid purity format", "Invalid concentration format", "Missing concentration unit", "Missing concentration value",
      "Invalid date format", "Name only", "Multicomponent structure",
      "Same name within the file cannot be committed", "Same name as a committed compound", "Missing required column",
      "Invalid exact mass format", "Invalid metabolite type", "Missing reference RT", "Invalid reference RT format"
    ),
    routed_to = c(
      rep("validate", 10L), "enrich", "review", "validate", "validate", "validate",
      "validate", "validate", "validate", "validate"
    ),
    guidance = c(
      "Fill in name, or exclude the row and re-validate.",
      "Change placeholders to blank or real values, then re-validate.",
      "Fix the InChIKey, or clear it and leave structure resolution for later.",
      "Fix the CAS number and checksum, or clear it and search again.",
      "Enter a positive integer PubChem CID, or clear it and let the system look it up.",
      "Change purity to a number between 0 and 100.",
      "Change concentration to a number ≥ 0.",
      "Fill in the concentration unit, or clear the value as well if there is no concentration.",
      "Fill in the concentration value, or clear the unit as well if there is no concentration.",
      "Use a valid YYYY-MM-DD date.",
      "No need to fill this in Validate; Enrich will query PubChem/CIR by name, then you choose among multiple candidates.",
      "In Review, confirm salt, multicomponent, or solvate structure and its neutral parent.",
      "Same name within the file cannot be committed",
      "Same name as a committed compound; rename or exclude",
      "Fix the source file and re-upload; missing required columns cannot continue.",
      "Change exact_mass to a number > 0.",
      "metabolite_type must be reference standards or standards.",
      "reference standards must include reference_rt_min.",
      "Change reference_rt_min to a number ≥ 0."
    ),
    stringsAsFactors = FALSE
  )
}

standard_issue_metadata <- function(issue_code, severity) {
  catalog <- standard_issue_catalog()
  matched <- catalog[catalog$issue_code == issue_code, , drop = FALSE]
  if (!nrow(matched)) {
    return(list(issue_type = issue_code, routed_to = "validate", guidance = "Inspect this issue, then re-validate.", action_status = "pending"))
  }
  route <- if (identical(severity, "error")) "validate" else matched$routed_to[[1L]]
  list(
    issue_type = matched$issue_type[[1L]],
    routed_to = route,
    guidance = matched$guidance[[1L]],
    action_status = if (identical(severity, "warning") && route %in% c("enrich", "review")) "routed" else "pending"
  )
}

standard_issue <- function(row_number, issue_code, field_name, field_value, severity, message,
                           duplicate_group_id = NA_character_) {
  metadata <- standard_issue_metadata(issue_code, severity)
  data.frame(
    row_number = as.integer(row_number),
    issue_code = issue_code,
    issue_type = metadata$issue_type,
    field_name = field_name %||% NA_character_,
    field_value = field_value %||% NA_character_,
    severity = severity,
    message = message,
    duplicate_group_id = duplicate_group_id %||% NA_character_,
    routed_to = metadata$routed_to,
    action_status = metadata$action_status,
    guidance = metadata$guidance,
    stringsAsFactors = FALSE
  )
}

decorate_standard_validation_issues <- function(issues) {
  if (!nrow(issues)) return(issues)
  required <- c("issue_type", "duplicate_group_id", "routed_to", "action_status", "guidance")
  for (column in required) {
    if (!column %in% names(issues)) issues[[column]] <- NA_character_
  }
  for (i in seq_len(nrow(issues))) {
    metadata <- standard_issue_metadata(issues$issue_code[[i]], issues$severity[[i]])
    if (is.na(issues$issue_type[[i]]) || !nzchar(issues$issue_type[[i]])) issues$issue_type[[i]] <- metadata$issue_type
    if (is.na(issues$routed_to[[i]]) || !nzchar(issues$routed_to[[i]])) issues$routed_to[[i]] <- metadata$routed_to
    if (is.na(issues$action_status[[i]]) || !nzchar(issues$action_status[[i]])) issues$action_status[[i]] <- metadata$action_status
    issues$guidance[[i]] <- metadata$guidance
  }
  issues
}

is_blank_upload_value <- function(x) {
  is.na(x) | !nzchar(trimws(as.character(x)))
}

is_placeholder_upload_value <- function(x) {
  !is_blank_upload_value(x) & tolower(trimws(as.character(x))) %in% c("unknown", "n/a", "na", "none", "null", "/", "-")
}

valid_cas_number <- function(x) {
  value <- gsub("[[:space:]]", "", as.character(x))
  if (!grepl("^[0-9]{2,7}-[0-9]{2}-[0-9]$", value)) return(FALSE)
  digits <- strsplit(gsub("-", "", value), "", fixed = TRUE)[[1L]]
  check_digit <- as.integer(tail(digits, 1L))
  body <- rev(as.integer(head(digits, -1L)))
  identical(as.integer(sum(body * seq_along(body)) %% 10L), check_digit)
}

normalize_inchikey <- function(x) {
  value <- toupper(trimws(as.character(x %||% "")))
  if (!nzchar(value) || identical(value, "NA")) return(NA_character_)
  value <- sub("^INCHIKEY[[:space:]]*=[[:space:]]*", "", value)
  value <- gsub("[[:space:]]+", "", value)
  if (!nzchar(value)) return(NA_character_)
  value
}

valid_inchikey <- function(x) {
  value <- normalize_inchikey(x)
  if (is.na(value)) return(FALSE)
  grepl("^[A-Z]{14}-[A-Z]{10}-[A-Z]$", value)
}

valid_positive_integer_text <- function(x) {
  grepl("^[1-9][0-9]*$", trimws(as.character(x)))
}

valid_iso_date <- function(x) {
  value <- trimws(as.character(x))
  if (!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", value)) return(FALSE)
  parsed <- suppressWarnings(as.Date(value, format = "%Y-%m-%d"))
  !is.na(parsed) && identical(format(parsed, "%Y-%m-%d"), value)
}

valid_numeric_text <- function(x, min = -Inf, max = Inf) {
  value <- suppressWarnings(as.numeric(trimws(as.character(x))))
  length(value) == 1L && is.finite(value) && value >= min && value <= max
}

canonical_metabolite_type <- function(x) {
  if (is_blank_upload_value(x)) return("standards")
  key <- tolower(trimws(gsub("[[:space:]_]+", " ", as.character(x))))
  if (key %in% c("reference standards", "reference standard")) return("reference standards")
  if (key %in% c("standards", "standard")) return("standards")
  NA_character_
}

is_reference_standard_type <- function(x) {
  identical(canonical_metabolite_type(x), "reference standards")
}

append_issue <- function(issues, issue) {
  if (is.null(issues)) issue else rbind(issues, issue)
}

duplicate_group_id <- function(prefix, key) {
  paste0(prefix, "-DUP-", toupper(substr(digest::digest(key, algo = "sha256", serialize = FALSE), 1L, 8L)))
}

validate_standard_rows <- function(conn, rows) {
  issues <- NULL
  fields <- standards_template_fields()

  for (i in seq_len(nrow(rows))) {
    row <- rows[i, , drop = FALSE]
    row_number <- row$row_number[[1L]]
    name <- row$name[[1L]]
    if (is_blank_upload_value(name)) {
      issues <- append_issue(issues, standard_issue(row_number, "required_name", "name", NA_character_, "error", "name is required."))
    }

    for (field in fields) {
      value <- row[[field]][[1L]]
      if (is_placeholder_upload_value(value)) {
        issues <- append_issue(issues, standard_issue(
          row_number, "placeholder_value", field, value, "warning",
          "Use blank cells for missing values; do not use unknown, N/A, / or -."
        ))
      }
    }

    inchikey <- row$inchikey[[1L]]
    if (!is_blank_upload_value(inchikey) && !valid_inchikey(inchikey)) {
      issues <- append_issue(issues, standard_issue(row_number, "invalid_inchikey", "inchikey", inchikey, "error", "InChIKey should be the 14-10-1 uppercase standard format."))
    }
    cas_id <- row$cas_id[[1L]]
    if (!is_blank_upload_value(cas_id) && !valid_cas_number(cas_id)) {
      issues <- append_issue(issues, standard_issue(row_number, "invalid_cas", "cas_id", cas_id, "error", "CAS format or checksum is invalid."))
    }
    pubchem_cid <- row$pubchem_cid[[1L]]
    if (!is_blank_upload_value(pubchem_cid) && !valid_positive_integer_text(pubchem_cid)) {
      issues <- append_issue(issues, standard_issue(row_number, "invalid_pubchem_cid", "pubchem_cid", pubchem_cid, "error", "PubChem CID must be positive-integer text."))
    }

    purity <- row$purity_value[[1L]]
    if (!is_blank_upload_value(purity) && !valid_numeric_text(purity, 0, 100)) {
      issues <- append_issue(issues, standard_issue(row_number, "invalid_purity", "purity_value", purity, "error", "Purity must be a number between 0 and 100."))
    }
    concentration <- row$concentration_value[[1L]]
    if (!is_blank_upload_value(concentration) && !valid_numeric_text(concentration, 0, Inf)) {
      issues <- append_issue(issues, standard_issue(row_number, "invalid_concentration", "concentration_value", concentration, "error", "Concentration must be a number ≥ 0."))
    }
    if (!is_blank_upload_value(concentration) && is_blank_upload_value(row$concentration_unit[[1L]])) {
      issues <- append_issue(issues, standard_issue(row_number, "missing_concentration_unit", "concentration_unit", NA_character_, "warning", "After filling a concentration value, also fill the concentration unit."))
    }
    if (!is_blank_upload_value(row$concentration_unit[[1L]]) && is_blank_upload_value(concentration)) {
      issues <- append_issue(issues, standard_issue(row_number, "missing_concentration_value", "concentration_value", NA_character_, "warning", "After filling a concentration unit, also fill the concentration value."))
    }
    for (date_field in "preparation_date") {
      value <- row[[date_field]][[1L]]
      if (!is_blank_upload_value(value) && !valid_iso_date(value)) {
        issues <- append_issue(issues, standard_issue(row_number, "invalid_date", date_field, value, "error", "The date must be a valid YYYY-MM-DD."))
      }
    }

    exact_mass <- if ("exact_mass" %in% names(row)) row$exact_mass[[1L]] else NA_character_
    if (!is_blank_upload_value(exact_mass) && !valid_numeric_text(exact_mass, 0, Inf)) {
      issues <- append_issue(issues, standard_issue(
        row_number, "invalid_exact_mass", "exact_mass", exact_mass, "error",
        "exact_mass must be a number ≥ 0."
      ))
    }
    metabolite_type <- if ("metabolite_type" %in% names(row)) row$metabolite_type[[1L]] else NA_character_
    if (!is_blank_upload_value(metabolite_type) && is.na(canonical_metabolite_type(metabolite_type))) {
      issues <- append_issue(issues, standard_issue(
        row_number, "invalid_metabolite_type", "metabolite_type", metabolite_type, "error",
        "metabolite_type must be reference standards or standards."
      ))
    }
    reference_rt <- if ("reference_rt_min" %in% names(row)) row$reference_rt_min[[1L]] else NA_character_
    if (is_reference_standard_type(metabolite_type) && is_blank_upload_value(reference_rt)) {
      issues <- append_issue(issues, standard_issue(
        row_number, "missing_reference_rt", "reference_rt_min", NA_character_, "error",
        "reference standards must include reference_rt_min."
      ))
    }
    if (!is_blank_upload_value(reference_rt) && !valid_numeric_text(reference_rt, 0, Inf)) {
      issues <- append_issue(issues, standard_issue(
        row_number, "invalid_reference_rt", "reference_rt_min", reference_rt, "error",
        "reference_rt_min must be a number ≥ 0."
      ))
    }

    identity_fields <- c("cas_id", "pubchem_cid", "inchikey", "smiles", "molecular_formula")
    if (!is_blank_upload_value(name) && all(vapply(identity_fields, function(field) is_blank_upload_value(row[[field]][[1L]]), logical(1L)))) {
      issues <- append_issue(issues, standard_issue(row_number, "name_only", "name", name, "warning", "Name only; later name search may return multiple candidates."))
    }
    smiles <- row$smiles[[1L]]
    if (!is_blank_upload_value(smiles) && grepl(".", smiles, fixed = TRUE)) {
      issues <- append_issue(issues, standard_issue(row_number, "multicomponent_smiles", "smiles", smiles, "warning", "SMILES contains a dot and may be a salt or multicomponent structure."))
    }
  }

  name_keys <- vapply(seq_len(nrow(rows)), function(i) {
    value <- rows$name[[i]]
    if (is_blank_upload_value(value)) paste0("row:", rows$row_number[[i]]) else trimws(as.character(value))
  }, character(1L))
  duplicate_names <- unique(name_keys[name_keys == trimws(name_keys) & !startsWith(name_keys, "row:") & (duplicated(name_keys) | duplicated(name_keys, fromLast = TRUE))])
  for (value in duplicate_names) {
    group_id <- duplicate_group_id("CMP", value)
    matched <- which(name_keys == value)
    for (i in matched) {
      issues <- append_issue(issues, standard_issue(
        rows$row_number[[i]], "within_file_compound_duplicate", "name", rows$name[[i]], "error",
        "The same compound name appears more than once in the file; rename or exclude the row.", group_id
      ))
    }
  }

  existing <- trimws(DBI::dbGetQuery(
    conn,
    "SELECT preferred_name FROM compounds WHERE project_fk = 1 AND deleted_at IS NULL"
  )$preferred_name)
  for (i in seq_len(nrow(rows))) {
    value <- if (is_blank_upload_value(rows$name[[i]])) NA_character_ else trimws(as.character(rows$name[[i]]))
    if (is.na(value)) next
    metabolite_type <- if ("metabolite_type" %in% names(rows)) rows$metabolite_type[[i]] else NA_character_
    if (value %in% existing && !is_reference_standard_type(metabolite_type)) {
      issues <- append_issue(issues, standard_issue(
        rows$row_number[[i]], "existing_compound_name_duplicate", "name", value, "error",
        "A compound with this name already exists in the project; import only adds records and cannot be used as an update."
      ))
    }
  }

  if (is.null(issues)) {
    issues <- data.frame(
      row_number = integer(), issue_code = character(), issue_type = character(), field_name = character(),
      field_value = character(), severity = character(), message = character(), duplicate_group_id = character(),
      routed_to = character(), action_status = character(), guidance = character(), stringsAsFactors = FALSE
    )
  }
  issues
}

validate_standard_import_batch <- function(project_root, batch_id) {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_standard_import_batch_record(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  if (batch$status[[1L]] %in% c("committed", "cancelled")) stop("A submitted or cancelled batch cannot be re-validated.", call. = FALSE)
  rows <- db_get_standard_import_rows(conn, batch$id[[1L]])
  included_rows <- rows[rows$validation_disposition == "included", , drop = FALSE]
  if (!nrow(included_rows)) stop("This batch has no staging rows in included status.", call. = FALSE)

  db_set_standard_batch_status(conn, batch$id[[1L]], "validating")
  succeeded <- FALSE
  on.exit({
    if (!succeeded) {
      try(db_set_standard_batch_status(conn, batch$id[[1L]], "failed"), silent = TRUE)
    }
  }, add = TRUE)

  issues <- validate_standard_rows(conn, included_rows)
  missing_columns <- jsonlite::fromJSON(batch$missing_columns_json[[1L]] %||% "[]")
  if ("name" %in% missing_columns) {
    issues <- append_issue(issues, standard_issue(
      NA_integer_, "missing_required_column", "name", NA_character_, "error", "The upload is missing required column name."
    ))
  }
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    db_clear_standard_validation_issues(conn, batch$id[[1L]])
    for (i in seq_len(nrow(issues))) {
      row_fk <- NA_integer_
      if (!is.na(issues$row_number[[i]])) {
        row_fk <- db_standard_import_row_fk(conn, batch$id[[1L]], issues$row_number[[i]])
      }
      db_insert_standard_validation_issue(conn, batch$id[[1L]], row_fk, issues[i, , drop = FALSE], now)
    }
    db_update_standard_row_validation_statuses(conn, batch$id[[1L]], now)
    db_finish_standard_validation(conn, batch$id[[1L]], now)
    db_insert_audit(conn, "standards_batch_validated", "import_batch", batch_id, list(issues = nrow(issues)))
  })
  succeeded <- TRUE
  get_standard_validation_summary(project_root, batch_id)
}

get_standard_validation_summary <- function(project_root, batch_id) {
  result <- get_standard_import_batch(project_root, batch_id)
  rows <- result$rows
  issues <- result$issues
  list(
    batch = result$batch,
    total = sum(rows$validation_disposition == "included"),
    excluded = sum(rows$validation_disposition == "excluded"),
    valid = sum(rows$validation_disposition == "included" & rows$validation_status == "valid"),
    warnings = sum(rows$validation_disposition == "included" & rows$validation_status == "warning"),
    errors = sum(rows$validation_disposition == "included" & rows$validation_status == "error"),
    issue_errors = sum(issues$severity == "error"),
    issue_warnings = sum(issues$severity == "warning"),
    input_duplicates = length(unique(issues$import_row_id[issues$issue_code %in% "within_file_compound_duplicate"])),
    existing_id_conflicts = sum(issues$issue_code == "existing_id_conflict"),
    rows = rows,
    issues = issues
  )
}

update_standard_import_field <- function(project_root, batch_id, import_row_id, field_name, field_value) {
  if (!field_name %in% standards_template_fields()) stop("This field cannot be edited on the Validate page.", call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_standard_import_batch_record(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  if (batch$status[[1L]] %in% c("committed", "cancelled")) stop("A submitted or cancelled batch cannot be modified.", call. = FALSE)
  row <- db_get_standard_import_row_record(conn, batch$id[[1L]], import_row_id)
  if (nrow(row) != 1L) stop("Cannot find the matching staging record.", call. = FALSE)

  old_value <- row[[field_name]][[1L]]
  new_value <- trim_to_null(field_value)
  normalized <- jsonlite::fromJSON(row$normalized_values_json[[1L]], simplifyVector = TRUE)
  normalized[[field_name]] <- if (is.null(new_value)) NA_character_ else new_value
  normalized_json <- jsonlite::toJSON(normalized, auto_unbox = TRUE, na = "null", null = "null")
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    db_invalidate_row_enrichment(conn, row$id[[1L]], now)
    db_update_standard_import_field(conn, row$id[[1L]], field_name, new_value, normalized_json, now)
    db_insert_manual_field_provenance(conn, batch$id[[1L]], row$id[[1L]], field_name, old_value, new_value, now)
    db_reset_standard_batch_validation(conn, batch$id[[1L]], now)
    db_insert_audit(conn, "standard_import_field_edited", "standard_import_row", import_row_id, list(field = field_name))
  })
  invisible(TRUE)
}

set_standard_import_row_disposition <- function(project_root, batch_id, import_row_id,
                                                disposition = c("excluded", "included"), note = NULL) {
  disposition <- match.arg(disposition)
  note <- trim_to_null(note)
  if (identical(disposition, "excluded") && is.null(note)) stop("Provide a reason when excluding a record.", call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_standard_import_batch_record(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  if (batch$status[[1L]] %in% c("committed", "cancelled")) stop("A submitted or cancelled batch cannot be modified.", call. = FALSE)
  row <- db_get_standard_import_row_record(conn, batch$id[[1L]], import_row_id)
  if (nrow(row) != 1L) stop("Cannot find the matching staging record.", call. = FALSE)
  if (identical(disposition, "excluded")) {
    included_count <- sum(db_get_standard_import_rows(conn, batch$id[[1L]])$validation_disposition == "included")
    if (included_count <= 1L) stop("A batch must keep at least one included record.", call. = FALSE)
  }
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    db_clear_row_enrichment(conn, row$id[[1L]])
    db_set_standard_row_disposition(conn, row$id[[1L]], disposition, note, now)
    db_reset_standard_batch_validation(conn, batch$id[[1L]], now)
    db_insert_audit(
      conn, paste0("standard_import_row_", disposition), "standard_import_row", import_row_id,
      list(note = note)
    )
  })
  invisible(TRUE)
}
