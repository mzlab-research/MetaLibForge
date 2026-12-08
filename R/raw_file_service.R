raw_file_supported_extensions <- function() c("mzML", "mzXML")

raw_file_format <- function(path) {
  extension <- sub("^.*[.]", "", basename(path))
  supported <- raw_file_supported_extensions()
  match_index <- match(tolower(extension), tolower(supported))
  if (is.na(match_index)) stop("Raw data must be mzML or mzXML.", call. = FALSE)
  supported[[match_index]]
}

raw_file_sample_labels <- function(file_name, instrument_sample = NULL) {
  acquisition_label <- sub("[.](mzML|mzXML)$", "", basename(file_name), ignore.case = TRUE)
  instrument_sample <- trim_to_null(instrument_sample)
  sample_name <- instrument_sample %||% acquisition_label
  sample_group <- sub("_(N?CE)[_-]?[0-9.]+$", "", acquisition_label, ignore.case = TRUE)
  if (!nzchar(sample_group)) sample_group <- acquisition_label
  list(sample_name = sample_name, acquisition_label = acquisition_label, sample_group = sample_group)
}

raw_file_polarity <- function(values) {
  values <- unique(stats::na.omit(values))
  has_positive <- any(values == 1L)
  has_negative <- any(values == 0L)
  if (has_positive && has_negative) return("mixed")
  if (has_positive) return("positive")
  if (has_negative) return("negative")
  NA_character_
}

raw_file_centroided <- function(values) {
  values <- unique(stats::na.omit(as.logical(values)))
  if (!length(values) || length(values) > 1L) return(NA_integer_)
  as.integer(values[[1L]])
}

read_raw_file_metadata <- function(source_path, original_name = basename(source_path)) {
  source_path <- normalize_project_path(source_path, must_work = TRUE)
  if (isTRUE(file.info(source_path)$isdir)) stop("The raw-data path must be a file.", call. = FALSE)
  format <- raw_file_format(original_name)
  if (!suppressWarnings(requireNamespace("mzR", quietly = TRUE))) {
    stop("Reading mzML/mzXML metadata requires the Bioconductor package mzR.", call. = FALSE)
  }

  handle <- tryCatch(
    suppressWarnings(mzR::openMSfile(source_path)),
    error = function(e) stop("Cannot parse the raw MS file: ", conditionMessage(e), call. = FALSE)
  )
  on.exit(try(close(handle), silent = TRUE), add = TRUE)
  header <- tryCatch(
    mzR::header(handle),
    error = function(e) stop("Cannot read the spectrum index: ", conditionMessage(e), call. = FALSE)
  )
  if (!nrow(header)) stop("The raw MS file contains no spectrum.", call. = FALSE)

  instrument <- tryCatch(mzR::instrumentInfo(handle), error = function(e) list())
  mode <- raw_file_polarity(header$polarity)
  if (identical(mode, "mixed")) {
    stop("One raw file contains both positive and negative spectra; split by mode first.", call. = FALSE)
  }
  labels <- raw_file_sample_labels(original_name, instrument$sample %||% NULL)
  ms1 <- header$msLevel == 1L
  ms2 <- header$msLevel == 2L
  collision_energies <- sort(unique(header$collisionEnergy[ms2 & !is.na(header$collisionEnergy)]))

  isolation_window <- NA_real_
  if (any(ms2) && all(c("isolationWindowLowerOffset", "isolationWindowUpperOffset") %in% names(header))) {
    widths <- header$isolationWindowLowerOffset[ms2] + header$isolationWindowUpperOffset[ms2]
    widths <- widths[is.finite(widths) & widths > 0]
    if (length(widths)) isolation_window <- stats::median(widths)
  }

  precursor_mz_completeness <- if (any(ms2)) mean(is.finite(header$precursorMZ[ms2])) else NA_real_
  precursor_charge_completeness <- if (any(ms2)) {
    charges <- header$precursorCharge[ms2]
    mean(!is.na(charges) & charges != 0L)
  } else NA_real_
  centroided <- raw_file_centroided(header$centroided)

  warnings <- character()
  if (is.na(mode)) warnings <- c(warnings, "The file did not provide a recognizable ion mode")
  if (!any(ms1)) warnings <- c(warnings, "The file has no MS1 spectrum")
  if (!any(ms2)) warnings <- c(warnings, "The file has no MS2 spectrum")
  if (is.na(centroided)) warnings <- c(warnings, "centroid status is missing or inconsistent")
  if (identical(centroided, 0L)) warnings <- c(warnings, "The file is not centroid data")
  if (any(ms2) && !length(collision_energies)) warnings <- c(warnings, "MS2 is missing collision energy")
  if (any(ms2) && is.finite(precursor_mz_completeness) && precursor_mz_completeness < 1) {
    warnings <- c(warnings, "Some MS2 scans are missing precursor m/z")
  }
  if (any(ms2) && is.finite(precursor_charge_completeness) && precursor_charge_completeness < 0.5) {
    warnings <- c(warnings, "Most MS2 precursor charges are undetermined")
  }

  metadata <- list(
    file_format = format,
    ion_mode = mode,
    sample_name = labels$sample_name,
    acquisition_label = labels$acquisition_label,
    sample_group = labels$sample_group,
    scan_count = nrow(header),
    ms1_scan_count = sum(ms1),
    ms2_scan_count = sum(ms2),
    start_rt_min = min(header$retentionTime, na.rm = TRUE) / 60,
    end_rt_min = max(header$retentionTime, na.rm = TRUE) / 60,
    centroided = centroided,
    instrument_manufacturer = trim_to_null(instrument$manufacturer %||% NULL),
    instrument_model = trim_to_null(instrument$model %||% NULL),
    acquisition_software = trim_to_null(instrument$software %||% NULL),
    collision_energies = as.numeric(collision_energies),
    precursor_mz_completeness = precursor_mz_completeness,
    precursor_charge_completeness = precursor_charge_completeness,
    isolation_window_mz = isolation_window,
    validation_status = if (length(warnings)) "warning" else "valid",
    validation_message = if (length(warnings)) paste(warnings, collapse = "; ") else NULL,
    warnings = warnings
  )
  metadata$metadata_json <- jsonlite::toJSON(
    list(
      scan_levels = sort(unique(header$msLevel)),
      polarity_values = sort(unique(stats::na.omit(header$polarity))),
      collision_energies = metadata$collision_energies,
      instrument = instrument,
      warnings = warnings
    ),
    auto_unbox = TRUE, null = "null", na = "null"
  )
  metadata$metadata_json <- as.character(metadata$metadata_json)
  metadata
}

raw_file_duplicate <- function(conn, checksum) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT raw_file_id, original_file_name, stored_relative_path",
      "FROM raw_files WHERE project_fk = 1 AND checksum_sha256 = ? AND deleted_at IS NULL"
    ),
    params = list(checksum)
  )
}

import_raw_file <- function(project_root, source_path, ion_mode = NULL, import_batch_id = NULL,
                            sample_name = NULL, original_name = basename(source_path), metadata = NULL,
                            inspect_metadata = FALSE, actor = "system") {
  source_path <- normalize_project_path(source_path, must_work = TRUE)
  if (isTRUE(file.info(source_path)$isdir)) stop("The raw-data path must be a file.", call. = FALSE)
  format <- raw_file_format(original_name)
  if (isTRUE(inspect_metadata) && is.null(metadata)) {
    metadata <- read_raw_file_metadata(source_path, original_name = original_name)
  }

  metadata_mode <- metadata$ion_mode %||% NULL
  if (is.null(trim_to_null(ion_mode))) ion_mode <- metadata_mode
  if (is.null(trim_to_null(ion_mode))) stop("Cannot detect ion mode; specify it manually.", call. = FALSE)
  ion_mode <- validate_ion_modes(ion_mode)
  if (length(ion_mode) != 1L) stop("Each raw file must specify one ion mode.", call. = FALSE)
  if (!is.null(metadata_mode) && !identical(metadata_mode, ion_mode)) {
    stop("The ion mode in the file metadata does not match the specified mode.", call. = FALSE)
  }

  project_root <- normalize_project_path(project_root, must_work = TRUE)
  checksum <- digest::digest(file = source_path, algo = "sha256")
  size <- unname(file.info(source_path)$size)
  conn <- db_connect_project(project_root)
  transaction_open <- FALSE
  on.exit({
    if (transaction_open && DBI::dbIsValid(conn)) try(DBI::dbRollback(conn), silent = TRUE)
    if (DBI::dbIsValid(conn)) DBI::dbDisconnect(conn)
  }, add = TRUE)

  duplicate <- raw_file_duplicate(conn, checksum)
  if (nrow(duplicate)) {
    stop("This raw file is already imported: ", duplicate$raw_file_id[[1L]], " (", duplicate$stored_relative_path[[1L]], ")", call. = FALSE)
  }

  enabled_modes <- db_get_acquisition_modes(conn, db_get_active_method(conn)$id[[1L]])
  if (!ion_mode %in% enabled_modes) {
    stop("This Project does not enable ", if (ion_mode == "positive") "positive" else "negative", " ion mode.", call. = FALSE)
  }

  batch_fk <- NA_integer_
  if (!is.null(trim_to_null(import_batch_id))) {
    batch <- DBI::dbGetQuery(
      conn,
      "SELECT id FROM import_batches WHERE batch_id = ? AND batch_type = 'raw_files' AND deleted_at IS NULL",
      params = list(import_batch_id)
    )
    if (nrow(batch) != 1L) stop("Cannot find the matching raw-file import batch.", call. = FALSE)
    batch_fk <- batch$id[[1L]]
  }

  target_path <- NULL
  completed <- FALSE
  on.exit({
    if (!completed && !is.null(target_path) && file.exists(target_path)) unlink(target_path, force = TRUE)
  }, add = TRUE)

  DBI::dbBegin(conn)
  transaction_open <- TRUE

  raw_file_id <- next_public_id(conn, "RAW_FILE")
  safe_name <- gsub("[^[:alnum:]_.-]+", "_", basename(original_name), perl = TRUE)
  relative_path <- gsub("\\\\", "/", file.path("raw", ion_mode, paste0(raw_file_id, "__", safe_name)))
  target_path <- file.path(project_root, relative_path)
  temporary_path <- paste0(target_path, ".uploading")
  on.exit(if (file.exists(temporary_path)) unlink(temporary_path, force = TRUE), add = TRUE)

  if (!file.copy(source_path, temporary_path, overwrite = FALSE, copy.mode = TRUE, copy.date = TRUE)) {
    stop("Cannot copy the raw file into the project directory.", call. = FALSE)
  }
  if (!file.rename(temporary_path, target_path)) stop("Cannot finish the atomic write of the raw file.", call. = FALSE)

  labels <- raw_file_sample_labels(original_name)
  resolved_sample_name <- trim_to_null(sample_name) %||% metadata$sample_name %||% labels$sample_name
  now <- utc_now()
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO raw_files(",
      "raw_file_id, project_fk, import_batch_fk, original_file_name, stored_relative_path,",
      "file_size_bytes, checksum_sha256, ion_mode, sample_name, imported_at, created_at, updated_at,",
      "file_format, validation_status, validation_message, processing_status, acquisition_label, sample_group,",
      "scan_count, ms1_scan_count, ms2_scan_count, start_rt_min, end_rt_min, centroided,",
      "instrument_manufacturer, instrument_model, acquisition_software, collision_energies_json,",
      "precursor_mz_completeness, precursor_charge_completeness, isolation_window_mz, metadata_json, validated_at",
      ") VALUES (?, 1, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
    ),
    params = list(
      raw_file_id, batch_fk, basename(original_name), relative_path, size, checksum,
      ion_mode, db_text(resolved_sample_name), now, now, now,
      format, metadata$validation_status %||% "uploaded", db_text(metadata$validation_message %||% NULL),
      "not_started", metadata$acquisition_label %||% labels$acquisition_label,
      metadata$sample_group %||% labels$sample_group,
      metadata$scan_count %||% NA_integer_, metadata$ms1_scan_count %||% NA_integer_,
      metadata$ms2_scan_count %||% NA_integer_, metadata$start_rt_min %||% NA_real_,
      metadata$end_rt_min %||% NA_real_, metadata$centroided %||% NA_integer_,
      db_text(metadata$instrument_manufacturer %||% NULL), db_text(metadata$instrument_model %||% NULL),
      db_text(metadata$acquisition_software %||% NULL),
      if (is.null(metadata$collision_energies)) NA_character_ else as.character(jsonlite::toJSON(metadata$collision_energies, auto_unbox = FALSE)),
      metadata$precursor_mz_completeness %||% NA_real_, metadata$precursor_charge_completeness %||% NA_real_,
      metadata$isolation_window_mz %||% NA_real_, db_text(metadata$metadata_json %||% NULL),
      if (is.null(metadata)) NA_character_ else now
    )
  )
  db_insert_audit(
    conn, "raw_file_imported", "raw_file", raw_file_id,
    list(
      path = relative_path, checksum = checksum, file_format = format, ion_mode = ion_mode,
      scan_count = metadata$scan_count %||% NULL,
      validation_status = metadata$validation_status %||% "uploaded"
    ),
    actor = actor
  )
  DBI::dbCommit(conn)
  transaction_open <- FALSE
  completed <- TRUE
  list(
    raw_file_id = raw_file_id, relative_path = relative_path,
    checksum_sha256 = checksum, ion_mode = ion_mode, metadata = metadata
  )
}

create_raw_file_import_batch <- function(project_root, batch_name, source_file_name = NULL, actor = "user") {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  batch_id <- NULL
  DBI::dbWithTransaction(conn, {
    batch_id <- next_public_id(conn, "BATCH")
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO import_batches(batch_id, project_fk, batch_type, name, status, source_file_name, created_at, updated_at)",
        "VALUES (?, 1, 'raw_files', ?, 'staged', ?, ?, ?)"
      ),
      params = list(batch_id, batch_name, db_text(source_file_name), now, now)
    )
    db_insert_audit(conn, "raw_file_batch_created", "import_batch", batch_id, list(name = batch_name), actor)
  })
  batch_id
}

update_raw_file_import_batch <- function(project_root, batch_id, status, details = list(), actor = "user") {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    DBI::dbExecute(
      conn,
      "UPDATE import_batches SET status = ?, updated_at = ? WHERE batch_id = ? AND batch_type = 'raw_files'",
      params = list(status, now, batch_id)
    )
    db_insert_audit(conn, paste0("raw_file_batch_", status), "import_batch", batch_id, details, actor)
  })
  invisible(batch_id)
}

list_raw_file_import_batches <- function(project_root) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT ib.batch_id, ib.name, ib.created_at,",
      "GROUP_CONCAT(DISTINCT rf.ion_mode) AS ion_modes",
      "FROM import_batches ib",
      "LEFT JOIN raw_files rf ON rf.import_batch_fk = ib.id AND rf.deleted_at IS NULL",
      "WHERE ib.batch_type = 'raw_files' AND ib.deleted_at IS NULL",
      "GROUP BY ib.id",
      "ORDER BY ib.created_at DESC"
    )
  )
}

rename_raw_file_import_batch <- function(project_root, batch_id, name, actor = "user") {
  name <- trimws(as.character(name %||% ""))
  if (!nzchar(name)) stop("Batch name cannot be empty.", call. = FALSE)
  batch_id <- trim_to_null(batch_id)
  if (is.null(batch_id)) stop("Specify the raw-file import batch.", call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    updated <- DBI::dbExecute(
      conn,
      paste(
        "UPDATE import_batches SET name = ?, updated_at = ?",
        "WHERE batch_id = ? AND batch_type = 'raw_files' AND deleted_at IS NULL"
      ),
      params = list(name, now, batch_id)
    )
    if (!identical(as.integer(updated), 1L)) {
      stop("Cannot find the matching raw-file import batch.", call. = FALSE)
    }
    db_insert_audit(conn, "raw_file_batch_renamed", "import_batch", batch_id, list(name = name), actor)
  })
  invisible(batch_id)
}

import_raw_file_batch <- function(project_root, files, fallback_ion_mode = NULL, batch_name = NULL,
                                  actor = "user", progress_callback = NULL) {
  if (!is.data.frame(files) || !all(c("source_path", "original_name") %in% names(files))) {
    stop("Batch import requires source_path and original_name.", call. = FALSE)
  }
  if (!nrow(files)) stop("Select at least one raw file.", call. = FALSE)
  if (!is.null(fallback_ion_mode) && !identical(fallback_ion_mode, "auto")) {
    fallback_ion_mode <- validate_ion_modes(fallback_ion_mode)
    if (length(fallback_ion_mode) != 1L) stop("Fallback ion mode must be a single mode.", call. = FALSE)
  } else fallback_ion_mode <- NULL

  batch_name <- trim_to_null(batch_name) %||% paste("Raw files", format(Sys.Date(), "%Y-%m-%d"))
  source_label <- if (nrow(files) == 1L) files$original_name[[1L]] else paste0(nrow(files), " files")
  batch_id <- create_raw_file_import_batch(project_root, batch_name, source_label, actor)
  results <- vector("list", nrow(files))

  for (i in seq_len(nrow(files))) {
    if (is.function(progress_callback)) progress_callback(i, nrow(files), files$original_name[[i]])
    results[[i]] <- tryCatch({
      metadata <- read_raw_file_metadata(files$source_path[[i]], files$original_name[[i]])
      if (is.na(metadata$ion_mode)) metadata$ion_mode <- fallback_ion_mode
      imported <- import_raw_file(
        project_root, files$source_path[[i]], ion_mode = metadata$ion_mode,
        import_batch_id = batch_id, original_name = files$original_name[[i]],
        metadata = metadata, actor = actor
      )
      data.frame(
        original_name = files$original_name[[i]], status = "imported",
        raw_file_id = imported$raw_file_id, ion_mode = imported$ion_mode,
        message = metadata$validation_message %||% "", stringsAsFactors = FALSE
      )
    }, error = function(e) {
      error_message <- conditionMessage(e)
      data.frame(
        original_name = files$original_name[[i]],
        status = if (grepl("Imported", error_message, fixed = TRUE)) "duplicate" else "failed",
        raw_file_id = NA_character_, ion_mode = NA_character_, message = error_message,
        stringsAsFactors = FALSE
      )
    })
  }

  results <- do.call(rbind, results)
  imported_count <- sum(results$status == "imported")
  final_status <- if (imported_count) "review" else "failed"
  update_raw_file_import_batch(
    project_root, batch_id, final_status,
    list(
      files = nrow(results), imported = imported_count,
      duplicate = sum(results$status == "duplicate"), failed = sum(results$status == "failed")
    ), actor
  )
  list(batch_id = batch_id, status = final_status, results = results)
}

list_raw_files <- function(project_root, import_batch_id = NULL) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  import_batch_id <- trim_to_null(import_batch_id)
  sql <- paste(
    "SELECT rf.*, ib.batch_id, ib.name AS batch_name",
    "FROM raw_files rf LEFT JOIN import_batches ib ON ib.id = rf.import_batch_fk",
    "WHERE rf.project_fk = 1 AND rf.deleted_at IS NULL"
  )
  params <- list()
  if (!is.null(import_batch_id)) {
    sql <- paste(sql, "AND ib.batch_id = ?")
    params <- list(import_batch_id)
  }
  sql <- paste(sql, "ORDER BY rf.imported_at DESC, rf.id DESC")
  if (length(params)) DBI::dbGetQuery(conn, sql, params = params) else DBI::dbGetQuery(conn, sql)
}

raw_file_workspace <- function(project_root, import_batch_id = NULL) {
  files <- list_raw_files(project_root, import_batch_id = import_batch_id)
  summary <- list(
    raw_files = nrow(files),
    positive_files = sum(files$ion_mode == "positive"),
    negative_files = sum(files$ion_mode == "negative"),
    ms1_scans = sum(files$ms1_scan_count, na.rm = TRUE),
    ms2_scans = sum(files$ms2_scan_count, na.rm = TRUE),
    warnings = sum(files$validation_status == "warning"),
    invalid = sum(files$validation_status == "invalid")
  )
  list(files = files, summary = summary)
}

raw_file_status_label <- function(status) {
  labels <- c(
    uploaded = "Uploaded", valid = "Pass", warning = "Has warnings", invalid = "Invalid",
    not_started = "Peak detection not run", queued = "Waiting", processing = "Processing",
    ready_for_mapping = "Peak detection finished", failed = "Processing failed"
  )
  result <- unname(labels[as.character(status)])
  result[is.na(result)] <- as.character(status)[is.na(result)]
  result
}
