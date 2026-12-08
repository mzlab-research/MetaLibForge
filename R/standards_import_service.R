standards_template_fields <- function() {
  c(
    "name", "metabolite_type", "molecular_formula", "exact_mass", "reference_rt_min",
    "supplier", "cas_id", "pubchem_cid", "inchikey", "smiles", "hmdb_id", "kegg_id",
    "chebi_id", "lipidmaps_id", "purity_value", "purity_unit", "standard_storage_condition",
    "solution_name", "concentration_value", "concentration_unit", "solvent",
    "preparation_date", "solution_storage_condition", "notes"
  )
}

standard_upload_aliases <- function() {
  c(
    cas = "cas_id",
    casid = "cas_id",
    pubchem = "pubchem_cid",
    pubchem_id = "pubchem_cid",
    cid = "pubchem_cid",
    inchi_key = "inchikey",
    formula = "molecular_formula",
    purity = "purity_value",
    concentration = "concentration_value",
    exactmass = "exact_mass",
    monoisotopic_mass = "exact_mass",
    type = "metabolite_type",
    compound_type = "metabolite_type",
    reference_rt = "reference_rt_min",
    rt = "reference_rt_min",
    rt_min = "reference_rt_min"
  )
}

normalize_standard_header <- function(x) {
  value <- trimws(as.character(x))
  value <- tolower(value)
  value <- gsub("[[:space:]./-]+", "_", value, perl = TRUE)
  value <- gsub("[^a-z0-9_]+", "", value, perl = TRUE)
  value <- gsub("_+", "_", value)
  value <- gsub("^_+|_+$", "", value)
  aliases <- standard_upload_aliases()
  matched <- aliases[value]
  value[!is.na(matched)] <- unname(matched[!is.na(matched)])
  value
}

read_standard_upload <- function(source_path, source_file_name = basename(source_path)) {
  source_path <- normalize_project_path(source_path, must_work = TRUE)
  if (isTRUE(file.info(source_path)$isdir)) stop("The compound upload path must be a file.", call. = FALSE)
  size <- unname(file.info(source_path)$size)
  if (is.na(size) || size > 20 * 1024^2) stop("The compound upload cannot exceed 20 MB.", call. = FALSE)

  extension <- tolower(tools::file_ext(source_file_name))
  sheet_name <- NA_character_
  if (identical(extension, "xlsx")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Reading Excel requires readxl; you can also save as CSV first and upload that.", call. = FALSE)
    }
    sheets <- readxl::excel_sheets(source_path)
    if (!length(sheets)) stop("The Excel file has no readable sheet.", call. = FALSE)
    sheet_name <- if ("standards" %in% sheets) "standards" else sheets[[1L]]
    data <- as.data.frame(
      readxl::read_xlsx(source_path, sheet = sheet_name, col_types = "text", .name_repair = "minimal"),
      stringsAsFactors = FALSE, check.names = FALSE
    )
  } else if (extension %in% c("csv", "tsv")) {
    separator <- if (identical(extension, "tsv")) "\t" else ","
    data <- utils::read.table(
      source_path,
      header = TRUE,
      sep = separator,
      quote = "\"",
      comment.char = "",
      colClasses = "character",
      stringsAsFactors = FALSE,
      check.names = FALSE,
      na.strings = "",
      fileEncoding = "UTF-8-BOM"
    )
  } else {
    stop("The compound list must be .xlsx, .csv, or .tsv.", call. = FALSE)
  }

  if (!ncol(data)) stop("The upload has no header row.", call. = FALSE)
  original_names <- names(data)
  normalized_names <- normalize_standard_header(original_names)
  if (any(!nzchar(normalized_names))) stop("The upload has blank or unrecognized headers.", call. = FALSE)
  if (anyDuplicated(normalized_names)) {
    duplicates <- unique(normalized_names[duplicated(normalized_names) | duplicated(normalized_names, fromLast = TRUE)])
    stop("Duplicate columns after header normalization: ", paste(duplicates, collapse = ", "), call. = FALSE)
  }
  names(data) <- normalized_names
  if (nrow(data) > 10000L) stop("Version one imports at most 10,000 rows per file.", call. = FALSE)
  if (!nrow(data)) stop("The upload has no compound data rows.", call. = FALSE)

  for (column in names(data)) {
    data[[column]] <- as.character(data[[column]])
    data[[column]] <- trimws(data[[column]])
    data[[column]][is.na(data[[column]]) | !nzchar(data[[column]])] <- NA_character_
  }

  expected <- standards_template_fields()
  detected <- names(data)
  unknown <- setdiff(detected, expected)
  missing <- setdiff(expected, detected)
  if (!"name" %in% detected) {
    stop("The upload is missing required column name. Use the new template.", call. = FALSE)
  }
  if (length(unknown)) {
    stop(
      paste0(
        "The upload contains deprecated or unrecognized columns: ", paste(unknown, collapse = ", "),
        ". Use the new template (24 columns, only name required)."
      ),
      call. = FALSE
    )
  }
  canonical <- data
  for (field in missing) canonical[[field]] <- NA_character_
  canonical <- canonical[, expected, drop = FALSE]

  list(
    data = canonical,
    raw_data = data,
    original_columns = original_names,
    detected_columns = detected,
    unknown_columns = unknown,
    missing_columns = missing,
    sheet_name = sheet_name,
    row_count = nrow(data),
    column_count = ncol(data),
    file_size_bytes = size,
    checksum_sha256 = digest::digest(file = source_path, algo = "sha256")
  )
}

standard_file_history <- function(project_root, checksum_sha256) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  db_standard_file_history(conn, checksum_sha256)
}

preview_standard_upload <- function(project_root, source_path, source_file_name = basename(source_path)) {
  parsed <- read_standard_upload(source_path, source_file_name = source_file_name)
  parsed$previous_imports <- standard_file_history(project_root, parsed$checksum_sha256)
  parsed
}

validate_standard_import_mode <- function(import_mode) {
  value <- trim_to_null(import_mode)
  if (is.null(value) || !identical(value, "new")) {
    stop("Invalid compound import mode.", call. = FALSE)
  }
  value
}

safe_upload_file_name <- function(x) {
  value <- gsub("[^[:alnum:]_.-]+", "_", basename(x), perl = TRUE)
  value <- gsub("_+", "_", value)
  if (!nzchar(value)) "standards_upload" else value
}

copy_standard_upload <- function(project_root, source_path, source_file_name, batch_id) {
  relative_directory <- file.path("imports", "standards", batch_id, "original")
  relative_path <- file.path(relative_directory, safe_upload_file_name(source_file_name))
  relative_path <- gsub("\\\\", "/", relative_path)
  target_directory <- file.path(project_root, relative_directory)
  dir.create(target_directory, recursive = TRUE, showWarnings = FALSE)
  target_path <- file.path(project_root, relative_path)
  temporary_path <- paste0(target_path, ".uploading")
  if (file.exists(target_path) || file.exists(temporary_path)) {
    stop("The batch raw-file destination path already exists.", call. = FALSE)
  }
  if (!file.copy(source_path, temporary_path, overwrite = FALSE, copy.mode = TRUE, copy.date = TRUE)) {
    stop("Cannot copy the compound list into the project directory.", call. = FALSE)
  }
  if (!file.rename(temporary_path, target_path)) {
    unlink(temporary_path, force = TRUE)
    stop("Cannot finish the atomic write of the compound list.", call. = FALSE)
  }
  list(relative_path = relative_path, target_path = target_path, target_directory = target_directory)
}

create_standard_import_batch <- function(project_root, source_path, source_file_name = basename(source_path),
                                         batch_name = NULL, import_mode = "new") {
  project_root <- normalize_project_path(project_root, must_work = TRUE)
  parsed <- read_standard_upload(source_path, source_file_name = source_file_name)
  import_mode <- validate_standard_import_mode(import_mode)
  batch_name <- trim_to_null(batch_name) %||% paste("Standards", format(Sys.Date(), "%Y-%m-%d"))
  if (nchar(batch_name, type = "chars") > 160L) stop("Batch name cannot exceed 160 characters.", call. = FALSE)

  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  copied <- NULL
  completed <- FALSE
  on.exit({
    if (!completed && !is.null(copied)) {
      if (file.exists(copied$target_path)) unlink(copied$target_path, force = TRUE)
      if (dir.exists(copied$target_directory) && !length(list.files(copied$target_directory, all.files = TRUE, no.. = TRUE))) {
        unlink(dirname(copied$target_directory), recursive = TRUE, force = TRUE)
      }
    }
  }, add = TRUE)

  DBI::dbBegin(conn)
  transaction_open <- TRUE
  on.exit(if (transaction_open) DBI::dbRollback(conn), add = TRUE)
  now <- utc_now()
  batch_id <- next_public_id(conn, "BATCH")
  copied <- copy_standard_upload(project_root, source_path, source_file_name, batch_id)
  batch_fk <- db_insert_standard_import_batch(conn, list(
    batch_id = batch_id,
    project_fk = 1L,
    batch_type = "standards",
    name = batch_name,
    status = "staged",
    import_mode = import_mode,
    source_file_name = basename(source_file_name),
    source_relative_path = copied$relative_path,
    source_sheet_name = db_text(parsed$sheet_name),
    source_checksum_sha256 = parsed$checksum_sha256,
    source_file_size_bytes = parsed$file_size_bytes,
    source_row_count = parsed$row_count,
    source_column_count = parsed$column_count,
    detected_columns_json = jsonlite::toJSON(parsed$detected_columns, auto_unbox = FALSE),
    unknown_columns_json = jsonlite::toJSON(parsed$unknown_columns, auto_unbox = FALSE),
    missing_columns_json = jsonlite::toJSON(parsed$missing_columns, auto_unbox = FALSE),
    created_at = now,
    updated_at = now
  ))

  fields <- standards_template_fields()
  for (i in seq_len(nrow(parsed$data))) {
    raw_values <- as.list(parsed$raw_data[i, , drop = FALSE])
    normalized_values <- as.list(parsed$data[i, , drop = FALSE])
    inserted <- db_insert_standard_import_row(
      conn, batch_fk, i, normalized_values,
      jsonlite::toJSON(raw_values, auto_unbox = TRUE, na = "null", null = "null"),
      jsonlite::toJSON(normalized_values, auto_unbox = TRUE, na = "null", null = "null"),
      now
    )
    provided <- fields[!is.na(parsed$data[i, fields, drop = TRUE])]
    for (field in provided) {
      db_insert_input_provenance(conn, batch_fk, inserted$id, field, parsed$data[[field]][[i]], now)
    }
  }
  db_insert_audit(
    conn, "standards_batch_created", "import_batch", batch_id,
    list(name = batch_name, import_mode = import_mode, rows = parsed$row_count, checksum = parsed$checksum_sha256)
  )
  DBI::dbCommit(conn)
  transaction_open <- FALSE
  completed <- TRUE
  get_standard_import_batch(project_root, batch_id)
}

list_standard_import_batches <- function(project_root, include_cancelled = TRUE) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  db_list_standard_import_batches(conn, include_cancelled = include_cancelled)
}

list_compound_import_batches <- function(project_root) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT ib.batch_id, ib.name, ib.created_at, COUNT(DISTINCT c.id) AS compound_count",
      "FROM import_batches ib",
      "JOIN standard_import_rows sir ON sir.import_batch_fk = ib.id AND sir.deleted_at IS NULL",
      "JOIN compounds c ON c.id = sir.committed_compound_fk AND c.deleted_at IS NULL AND c.review_status = 'approved'",
      "WHERE ib.project_fk = 1 AND ib.batch_type = 'standards' AND ib.deleted_at IS NULL",
      "GROUP BY ib.id",
      "ORDER BY ib.created_at DESC"
    )
  )
}

get_standard_import_batch <- function(project_root, batch_id) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_standard_import_batch_record(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  rows <- db_get_standard_import_rows(conn, batch$id[[1L]])
  issues <- db_get_standard_validation_issues(conn, batch$id[[1L]])
  issues <- decorate_standard_validation_issues(issues)
  list(batch = batch[1L, , drop = FALSE], rows = rows, issues = issues)
}

cancel_standard_import_batch <- function(project_root, batch_id) {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch <- db_get_standard_import_batch_record(conn, batch_id)
  if (nrow(batch) != 1L) stop("Cannot find the compound import batch.", call. = FALSE)
  if (batch$status[[1L]] %in% c("committed", "cancelled")) {
    stop("A submitted or cancelled batch cannot be cancelled again.", call. = FALSE)
  }
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    db_set_standard_batch_status(conn, batch$id[[1L]], "cancelled", now)
    db_insert_audit(conn, "standards_batch_cancelled", "import_batch", batch_id)
  })
  invisible(get_standard_import_batch(project_root, batch_id))
}
