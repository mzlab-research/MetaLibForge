raw_processing_defaults <- function() {
  list(
    ppm = 10,
    peakwidth_min_sec = 3,
    peakwidth_max_sec = 30,
    snthresh = 5,
    prefilter_scans = 3,
    prefilter_intensity = 100,
    fitgauss = TRUE,
    min_apex_intensity = 1000,
    min_signal_to_noise = 3,
    qc_peakwidth_min_sec = 2,
    qc_peakwidth_max_sec = 90,
    match_ppm = 10,
    rt_window_min = 0.3,
    ms2_ppm = 20,
    ms2_rt_extension_min = 0.1
  )
}

validate_raw_processing_parameters <- function(parameters = raw_processing_defaults()) {
  defaults <- raw_processing_defaults()
  parameters <- utils::modifyList(defaults, parameters %||% list())
  numeric_positive <- c(
    "ppm", "peakwidth_min_sec", "peakwidth_max_sec", "snthresh", "prefilter_scans",
    "prefilter_intensity", "min_apex_intensity", "min_signal_to_noise",
    "qc_peakwidth_min_sec", "qc_peakwidth_max_sec", "match_ppm", "rt_window_min",
    "ms2_ppm", "ms2_rt_extension_min"
  )
  for (field in numeric_positive) {
    value <- suppressWarnings(as.numeric(parameters[[field]]))
    if (!is.finite(value) || value < 0) stop("Invalid raw processing parameters: ", field, call. = FALSE)
    parameters[[field]] <- value
  }
  parameters$prefilter_scans <- as.integer(parameters$prefilter_scans)
  parameters$fitgauss <- isTRUE(parameters$fitgauss)
  if (parameters$peakwidth_min_sec >= parameters$peakwidth_max_sec) stop("centWave peak width range is invalid.", call. = FALSE)
  if (parameters$qc_peakwidth_min_sec >= parameters$qc_peakwidth_max_sec) stop("Invalid peak-width range.", call. = FALSE)
  parameters
}

raw_mapping_compounds <- function(project_root, raw_file_id, compound_batch_id = NULL) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  raw_file <- DBI::dbGetQuery(
    conn,
    "SELECT id, raw_file_id, ion_mode FROM raw_files WHERE raw_file_id = ? AND deleted_at IS NULL",
    params = list(raw_file_id)
  )
  if (nrow(raw_file) != 1L) stop("Cannot find the Raw File.", call. = FALSE)
  method_id <- db_get_active_method(conn)$id[[1L]]
  compound_batch_id <- trim_to_null(compound_batch_id)
  sql <- paste(
    "SELECT c.id, c.compound_id, c.preferred_name, c.uploaded_name, c.cas_id, COUNT(DISTINCT it.id) AS ion_target_count,",
    "MAX(CASE WHEN m.id IS NOT NULL AND m.deleted_at IS NULL THEN 1 ELSE 0 END) AS mapped,",
    "MIN(ib.batch_id) AS import_batch_id, MIN(ib.name) AS import_batch_name",
    "FROM compounds c",
    "LEFT JOIN ion_targets it ON it.compound_fk = c.id AND it.method_config_fk = ? AND it.ion_mode = ? AND it.deleted_at IS NULL",
    "LEFT JOIN raw_file_compound_mappings m ON m.compound_fk = c.id AND m.raw_file_fk = ?",
    "LEFT JOIN standard_import_rows sir ON sir.committed_compound_fk = c.id AND sir.deleted_at IS NULL",
    "LEFT JOIN import_batches ib ON ib.id = sir.import_batch_fk AND ib.batch_type = 'standards' AND ib.deleted_at IS NULL",
    "WHERE c.project_fk = 1 AND c.review_status = 'approved' AND c.deleted_at IS NULL"
  )
  params <- list(method_id, raw_file$ion_mode[[1L]], raw_file$id[[1L]])
  if (!is.null(compound_batch_id)) {
    sql <- paste(sql, "AND ib.batch_id = ?")
    params <- c(params, list(compound_batch_id))
  }
  sql <- paste(
    sql,
    "GROUP BY c.id, c.compound_id, c.preferred_name, c.uploaded_name, c.cas_id",
    "ORDER BY c.preferred_name COLLATE NOCASE, c.compound_id"
  )
  DBI::dbGetQuery(conn, sql, params = params)
}

merge_raw_mapping_selection <- function(all_compounds, visible_compounds, checked_ids) {
  checked_ids <- unique(as.character(checked_ids %||% character()))
  if (is.null(all_compounds) || !nrow(all_compounds)) return(checked_ids)
  visible_ids <- if (is.null(visible_compounds) || !nrow(visible_compounds)) {
    character()
  } else {
    as.character(visible_compounds$compound_id)
  }
  kept <- as.character(all_compounds$compound_id[all_compounds$mapped == 1L & !(all_compounds$compound_id %in% visible_ids)])
  unique(c(kept, checked_ids))
}

save_raw_file_mapping <- function(project_root, raw_file_id, compound_ids,
                                  mapping_source = "manual", actor = "user") {
  mapping_source <- match.arg(mapping_source, c("manual", "upload", "system"))
  compound_ids <- unique(as.character(compound_ids %||% character()))
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    raw_file <- DBI::dbGetQuery(
      conn,
      "SELECT id, raw_file_id, ion_mode FROM raw_files WHERE raw_file_id = ? AND deleted_at IS NULL",
      params = list(raw_file_id)
    )
    if (nrow(raw_file) != 1L) stop("Cannot find the Raw File.", call. = FALSE)
    selected <- data.frame()
    if (length(compound_ids)) {
      placeholders <- paste(rep("?", length(compound_ids)), collapse = ",")
      selected <- DBI::dbGetQuery(
        conn,
        paste0(
          "SELECT DISTINCT c.id, c.compound_id FROM compounds c ",
          "WHERE c.project_fk = 1 AND c.deleted_at IS NULL AND c.review_status = 'approved' ",
          "AND c.compound_id IN (", placeholders, ")"
        ),
        params = as.list(compound_ids)
      )
      missing <- setdiff(compound_ids, selected$compound_id)
      if (length(missing)) {
        stop("These Compounds are missing or unreviewed: ", paste(missing, collapse = ", "), call. = FALSE)
      }
    }

    old <- DBI::dbGetQuery(
      conn,
      paste(
        "SELECT m.id, c.compound_id FROM raw_file_compound_mappings m",
        "JOIN compounds c ON c.id = m.compound_fk",
        "WHERE m.raw_file_fk = ? AND m.deleted_at IS NULL"
      ),
      params = list(raw_file$id[[1L]])
    )
    DBI::dbExecute(
      conn,
      "UPDATE raw_file_compound_mappings SET deleted_at = ?, updated_at = ? WHERE raw_file_fk = ? AND deleted_at IS NULL",
      params = list(now, now, raw_file$id[[1L]])
    )
    if (nrow(selected)) {
      for (i in seq_len(nrow(selected))) {
        historical <- DBI::dbGetQuery(
          conn,
          paste(
            "SELECT id FROM raw_file_compound_mappings",
            "WHERE raw_file_fk = ? AND compound_fk = ? ORDER BY id DESC LIMIT 1"
          ),
          params = list(raw_file$id[[1L]], selected$id[[i]])
        )
        if (nrow(historical)) {
          DBI::dbExecute(
            conn,
            paste(
              "UPDATE raw_file_compound_mappings SET mapping_source = ?, created_by = ?,",
              "updated_at = ?, deleted_at = NULL WHERE id = ?"
            ),
            params = list(mapping_source, actor, now, historical$id[[1L]])
          )
        } else {
          DBI::dbExecute(
            conn,
            paste(
              "INSERT INTO raw_file_compound_mappings(",
              "raw_file_fk, compound_fk, mapping_source, created_by, created_at, updated_at)",
              "VALUES (?, ?, ?, ?, ?, ?)"
            ),
            params = list(raw_file$id[[1L]], selected$id[[i]], mapping_source, actor, now, now)
          )
        }
      }
    }
    DBI::dbExecute(
      conn,
      "UPDATE raw_files SET updated_at = ? WHERE id = ?",
      params = list(now, raw_file$id[[1L]])
    )
    db_insert_audit(
      conn, "raw_file_mapping_saved", "raw_file", raw_file_id,
      list(previous_compounds = old$compound_id, compounds = compound_ids, source = mapping_source), actor
    )
  })
  invisible(raw_file_id)
}

raw_mapping_template <- function() {
  data.frame(
    raw_file_id = character(), raw_file_name = character(), sample_name = character(), ion_mode = character(),
    compound_id = character(), compound_name = character(), stringsAsFactors = FALSE
  )
}

normalize_raw_mapping_name_source <- function(name_source = "uploaded_name") {
  name_source <- trim_to_null(name_source) %||% "uploaded_name"
  if (!name_source %in% c("uploaded_name", "preferred_name")) {
    stop("Mapping table name source must be uploaded_name or preferred_name.", call. = FALSE)
  }
  name_source
}

read_raw_mapping_upload <- function(project_root, source_path, source_file_name = basename(source_path),
                                    name_source = "uploaded_name") {
  name_source <- normalize_raw_mapping_name_source(name_source)
  extension <- tolower(tools::file_ext(source_file_name))
  if (extension == "xlsx") {
    if (!requireNamespace("readxl", quietly = TRUE)) stop("Reading an Excel mapping table requires readxl.", call. = FALSE)
    sheets <- readxl::excel_sheets(source_path)
    sheet <- if ("mapping" %in% sheets) "mapping" else sheets[[1L]]
    data <- as.data.frame(readxl::read_xlsx(source_path, sheet = sheet, col_types = "text"), stringsAsFactors = FALSE)
  } else if (extension %in% c("csv", "tsv")) {
    data <- utils::read.table(
      source_path, header = TRUE, sep = if (extension == "tsv") "\t" else ",",
      quote = "\"", comment.char = "", colClasses = "character", stringsAsFactors = FALSE,
      check.names = FALSE, na.strings = "", fileEncoding = "UTF-8-BOM"
    )
  } else stop("Mapping tables must be XLSX, CSV, or TSV.", call. = FALSE)
  names(data) <- gsub("[^a-z0-9_]+", "_", tolower(trimws(names(data))))
  expected <- names(raw_mapping_template())
  for (field in setdiff(expected, names(data))) data[[field]] <- NA_character_
  data <- data[, expected, drop = FALSE]
  if (!nrow(data)) stop("The mapping table has no data rows.", call. = FALSE)
  for (field in names(data)) {
    data[[field]] <- trimws(as.character(data[[field]]))
    data[[field]][is.na(data[[field]]) | !nzchar(data[[field]])] <- NA_character_
  }

  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  files <- DBI::dbGetQuery(conn, "SELECT id, raw_file_id, original_file_name, sample_name, ion_mode FROM raw_files WHERE deleted_at IS NULL")
  compounds <- DBI::dbGetQuery(conn, "SELECT id, compound_id, preferred_name, uploaded_name FROM compounds WHERE project_fk = 1 AND review_status = 'approved' AND deleted_at IS NULL")
  results <- vector("list", nrow(data))
  for (i in seq_len(nrow(data))) {
    file_hits <- if (!is.na(data$raw_file_id[[i]])) {
      files[files$raw_file_id == data$raw_file_id[[i]], , drop = FALSE]
    } else if (!is.na(data$raw_file_name[[i]])) {
      files[files$original_file_name == data$raw_file_name[[i]], , drop = FALSE]
    } else if (!is.na(data$sample_name[[i]])) {
      files[files$sample_name == data$sample_name[[i]], , drop = FALSE]
    } else files[0, , drop = FALSE]
    if (!is.na(data$ion_mode[[i]]) && nrow(file_hits)) {
      mode <- tolower(data$ion_mode[[i]])
      mode <- if (mode %in% c("positive", "pos", "esi+", "+")) "positive" else if (mode %in% c("negative", "neg", "esi-", "-")) "negative" else mode
      file_hits <- file_hits[file_hits$ion_mode == mode, , drop = FALSE]
    }
    compound_hits <- if (!is.na(data$compound_id[[i]])) {
      compounds[compounds$compound_id == data$compound_id[[i]], , drop = FALSE]
    } else if (!is.na(data$compound_name[[i]])) {
      wanted <- tolower(data$compound_name[[i]])
      lookup_names <- if (identical(name_source, "preferred_name")) {
        compounds$preferred_name
      } else {
        coalesce_uploaded_name(compounds$uploaded_name, compounds$preferred_name)
      }
      compounds[tolower(lookup_names) == wanted, , drop = FALSE]
    } else compounds[0, , drop = FALSE]
    status <- "matched"
    message <- ""
    if (nrow(file_hits) != 1L) {
      status <- if (nrow(file_hits)) "ambiguous" else "not_found"
      message <- "Raw File cannot be matched uniquely"
    } else if (nrow(compound_hits) != 1L) {
      status <- if (nrow(compound_hits)) "ambiguous" else "not_found"
      message <- "Compound cannot be matched uniquely"
    }
    results[[i]] <- data.frame(
      row = i, raw_file_id = if (nrow(file_hits) == 1L) file_hits$raw_file_id[[1L]] else NA_character_,
      raw_file_name = data$raw_file_name[[i]] %||% NA_character_,
      compound_id = if (nrow(compound_hits) == 1L) compound_hits$compound_id[[1L]] else NA_character_,
      compound_name = data$compound_name[[i]] %||% NA_character_, status = status, message = message,
      stringsAsFactors = FALSE
    )
  }
  result <- do.call(rbind, results)
  duplicate <- duplicated(result[, c("raw_file_id", "compound_id")]) & result$status == "matched"
  result$status[duplicate] <- "duplicate"
  result$message[duplicate] <- "Duplicate mapping-table relation, will ignore"
  result
}

apply_raw_mapping_upload <- function(project_root, preview, actor = "user") {
  matched <- preview[preview$status == "matched", , drop = FALSE]
  if (!nrow(matched)) stop("The mapping table has no matching rows to apply.", call. = FALSE)
  for (raw_file_id in unique(matched$raw_file_id)) {
    existing <- raw_mapping_compounds(project_root, raw_file_id)
    compound_ids <- unique(c(existing$compound_id[existing$mapped == 1L], matched$compound_id[matched$raw_file_id == raw_file_id]))
    save_raw_file_mapping(project_root, raw_file_id, compound_ids, mapping_source = "upload", actor = actor)
  }
  invisible(nrow(matched))
}

raw_files_pending_processing <- function(project_root) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  rows <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT DISTINCT rf.raw_file_id",
      "FROM raw_files rf",
      "JOIN raw_file_compound_mappings m ON m.raw_file_fk = rf.id AND m.deleted_at IS NULL",
      "LEFT JOIN raw_processing_runs r ON r.raw_file_fk = rf.id AND r.is_current = 1",
      "WHERE rf.deleted_at IS NULL AND (",
      "r.id IS NULL OR r.status NOT IN ('queued', 'running', 'completed')",
      ")",
      "ORDER BY rf.imported_at, rf.id"
    )
  )
  if (!nrow(rows)) character() else rows$raw_file_id
}

raw_files_no_pending_processing_message <- function() {
  "No mapped raw files are waiting to be processed. Go to Sample Mapping first (step 3)."
}

start_mapped_raw_processing <- function(project_root, parameters = raw_processing_defaults(), actor = "user") {
  pending <- raw_files_pending_processing(project_root)
  if (!length(pending)) return(character())
  vapply(
    pending,
    function(raw_file_id) create_raw_processing_run(project_root, raw_file_id, parameters, actor = actor),
    character(1L)
  )
}

create_raw_processing_run <- function(project_root, raw_file_id, parameters = raw_processing_defaults(), actor = "user") {
  parameters <- validate_raw_processing_parameters(parameters)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  run_id <- NULL
  DBI::dbWithTransaction(conn, {
    raw_file <- DBI::dbGetQuery(conn, "SELECT id FROM raw_files WHERE raw_file_id = ? AND deleted_at IS NULL", params = list(raw_file_id))
    if (nrow(raw_file) != 1L) stop("Cannot find the Raw File.", call. = FALSE)
    active <- DBI::dbGetQuery(
      conn,
      "SELECT status FROM raw_processing_runs WHERE raw_file_fk = ? AND is_current = 1",
      params = list(raw_file$id[[1L]])
    )
    if (nrow(active) && active$status[[1L]] %in% c("queued", "running")) stop("This file already has a running peak-detection task.", call. = FALSE)
    DBI::dbExecute(conn, "UPDATE raw_processing_runs SET is_current = 0, updated_at = ? WHERE raw_file_fk = ? AND is_current = 1", params = list(now, raw_file$id[[1L]]))
    run_id <- next_public_id(conn, "RAW_PROCESSING_RUN")
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO raw_processing_runs(processing_run_id, raw_file_fk, status, is_current, parameter_json,",
        "progress_message, created_at, updated_at) VALUES (?, ?, 'queued', 1, ?, 'Waiting for background task', ?, ?)"
      ),
      params = list(run_id, raw_file$id[[1L]], as.character(jsonlite::toJSON(parameters, auto_unbox = TRUE)), now, now)
    )
    DBI::dbExecute(conn, "UPDATE raw_files SET processing_status = 'queued', updated_at = ? WHERE id = ?", params = list(now, raw_file$id[[1L]]))
    db_insert_audit(conn, "raw_processing_queued", "raw_processing_run", run_id, list(raw_file_id = raw_file_id, parameters = parameters), actor)
  })
  run_id
}

update_raw_processing_progress <- function(project_root, processing_run_id, status, message = NULL, error = NULL) {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  raw_status <- if (status == "running") "processing" else if (status == "failed") "failed" else if (status == "completed") "ready_for_mapping" else "queued"
  DBI::dbWithTransaction(conn, {
    run <- DBI::dbGetQuery(conn, "SELECT id, raw_file_fk FROM raw_processing_runs WHERE processing_run_id = ?", params = list(processing_run_id))
    if (nrow(run) != 1L) stop("Cannot find the processing run.", call. = FALSE)
    DBI::dbExecute(
      conn,
      paste(
        "UPDATE raw_processing_runs SET status = ?, progress_message = ?, error_message = ?,",
        "started_at = CASE WHEN ? = 'running' AND started_at IS NULL THEN ? ELSE started_at END,",
        "completed_at = CASE WHEN ? IN ('completed', 'failed') THEN ? ELSE completed_at END, updated_at = ? WHERE id = ?"
      ),
      params = list(status, db_text(message), db_text(error), status, now, status, now, now, run$id[[1L]])
    )
    DBI::dbExecute(conn, "UPDATE raw_files SET processing_status = ?, updated_at = ? WHERE id = ?", params = list(raw_status, now, run$raw_file_fk[[1L]]))
  })
  invisible(processing_run_id)
}

raw_peak_quality <- function(peaks, parameters) {
  window_width <- peaks[, "rtmax"] - peaks[, "rtmin"]
  intensity <- peaks[, "maxo"]
  area <- if ("into" %in% colnames(peaks)) peaks[, "into"] else rep(NA_real_, nrow(peaks))
  fwhm <- 0.94 * area / intensity
  width <- ifelse(is.finite(fwhm) & fwhm > 0, fwhm, window_width)
  sn <- peaks[, "sn"]
  rejected <- !is.finite(intensity) | intensity < parameters$min_apex_intensity |
    width < parameters$qc_peakwidth_min_sec | width > parameters$qc_peakwidth_max_sec
  warning <- !rejected & (!is.finite(sn) | sn < parameters$min_signal_to_noise)
  status <- ifelse(rejected, "rejected_by_qc", ifelse(warning, "warning", "qualified"))
  intensity_denominator <- max(log1p(pmax(intensity, 0)), na.rm = TRUE)
  if (!is.finite(intensity_denominator) || intensity_denominator <= 0) intensity_denominator <- 1
  intensity_score <- pmin(log1p(pmax(intensity, 0)) / intensity_denominator, 1)
  sn_score <- pmin(pmax(sn, 0) / 20, 1)
  gauss <- if ("egauss" %in% colnames(peaks)) 1 - pmin(pmax(peaks[, "egauss"], 0), 1) else rep(0.5, nrow(peaks))
  score <- rowMeans(cbind(intensity_score, sn_score, gauss), na.rm = TRUE)
  list(status = status, score = pmin(pmax(score, 0), 1), width = width)
}

raw_processing_target_rows <- function(conn, raw_file_fk) {
  method_id <- db_get_active_method(conn)$id[[1L]]
  ion_mode <- DBI::dbGetQuery(conn, "SELECT ion_mode FROM raw_files WHERE id = ?", params = list(raw_file_fk))$ion_mode[[1L]]
  ms <- db_get_ms_methods(conn, method_id)[[ion_mode]]
  adducts <- validate_method_adducts(ion_mode, method_adducts(ms))
  placeholders <- paste(rep("?", length(adducts)), collapse = ",")
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT m.id AS mapping_fk, it.id AS ion_target_fk, it.ion_target_id, it.theoretical_mz,",
      "c.compound_id, c.preferred_name, c.uploaded_name, it.adduct, CAST(NULL AS REAL) AS reference_rt_min",
      "FROM raw_file_compound_mappings m",
      "JOIN raw_files rf ON rf.id = m.raw_file_fk",
      "JOIN compounds c ON c.id = m.compound_fk",
      "JOIN ion_targets it ON it.compound_fk = c.id AND it.method_config_fk = ? AND it.ion_mode = rf.ion_mode",
      "AND it.deleted_at IS NULL AND it.adduct IN (", placeholders, ")",
      "WHERE m.raw_file_fk = ? AND m.deleted_at IS NULL",
      "ORDER BY c.compound_id, it.theoretical_mz"
    ),
    params = c(list(method_id), as.list(adducts), list(raw_file_fk))
  )
}

match_detected_peaks <- function(peaks, targets, parameters) {
  if (!nrow(peaks) || !nrow(targets)) return(data.frame())
  rows <- list()
  index <- 0L
  usable <- peaks$quality_status != "rejected_by_qc"
  for (i in seq_len(nrow(targets))) {
    ppm <- (peaks$mz - targets$theoretical_mz[[i]]) / targets$theoretical_mz[[i]] * 1e6
    keep <- usable & abs(ppm) <= parameters$match_ppm
    hits <- which(keep)
    if (!length(hits)) next
    ordering <- order(abs(ppm[hits]), -peaks$quality_score[hits], -peaks$apex_intensity[hits])
    hits <- hits[ordering]
    for (rank in seq_along(hits)) {
      j <- hits[[rank]]
      mass_score <- max(0, 1 - abs(ppm[[j]]) / parameters$match_ppm)
      rt_score <- 0.5
      score <- 0.5 * mass_score + 0.3 * rt_score + 0.2 * peaks$quality_score[[j]]
      index <- index + 1L
      rows[[index]] <- data.frame(
        mapping_fk = targets$mapping_fk[[i]], ion_target_fk = targets$ion_target_fk[[i]],
        detected_peak_fk = peaks$id[[j]], reference_rt_min = NA_real_,
        mass_error_ppm = ppm[[j]], rt_error_min = NA_real_,
        match_strategy = "mz_only", candidate_rank = rank, match_score = pmin(pmax(score, 0), 1),
        stringsAsFactors = FALSE
      )
    }
  }
  if (!length(rows)) data.frame() else do.call(rbind, rows)
}

associate_candidate_ms2 <- function(candidates, peaks, ms2_header, parameters) {
  if (!nrow(candidates) || !nrow(ms2_header)) return(list(spectra = data.frame(), associations = data.frame()))
  associations <- list()
  index <- 0L
  for (i in seq_len(nrow(candidates))) {
    peak <- peaks[match(candidates$detected_peak_fk[[i]], peaks$id), , drop = FALSE]
    ppm <- (ms2_header$precursorMZ - candidates$theoretical_mz[[i]]) / candidates$theoretical_mz[[i]] * 1e6
    rt_min <- peak$rt_min[[1L]] - parameters$ms2_rt_extension_min
    rt_max <- peak$rt_max[[1L]] + parameters$ms2_rt_extension_min
    keep <- is.finite(ppm) & abs(ppm) <= parameters$ms2_ppm &
      ms2_header$retention_time_min >= rt_min & ms2_header$retention_time_min <= rt_max
    hits <- which(keep)
    if (!length(hits)) next
    quality_order <- order(-ifelse(is.finite(ms2_header$precursorIntensity[hits]), ms2_header$precursorIntensity[hits], -Inf),
                           -ifelse(is.finite(ms2_header$totIonCurrent[hits]), ms2_header$totIonCurrent[hits], -Inf))
    hits <- hits[quality_order]
    for (rank in seq_along(hits)) {
      j <- hits[[rank]]
      index <- index + 1L
      associations[[index]] <- data.frame(
        candidate_match_fk = candidates$id[[i]], scan_index = ms2_header$scan_index[[j]],
        precursor_error_ppm = ppm[[j]],
        rt_distance_min = abs(ms2_header$retention_time_min[[j]] - peak$apex_rt_min[[1L]]),
        association_score = max(0, 1 - abs(ppm[[j]]) / parameters$ms2_ppm),
        is_primary = as.integer(rank == 1L), stringsAsFactors = FALSE
      )
    }
  }
  if (!length(associations)) return(list(spectra = data.frame(), associations = data.frame()))
  associations <- do.call(rbind, associations)
  spectra <- ms2_header[match(unique(associations$scan_index), ms2_header$scan_index), , drop = FALSE]
  list(spectra = spectra, associations = associations)
}

run_raw_file_processing <- function(project_root, processing_run_id, actor = "system", warm_caches = TRUE) {
  parameters <- NULL
  write_conn <- NULL
  transaction_open <- FALSE
  tryCatch({
    update_raw_processing_progress(project_root, processing_run_id, "running", "Reading the file and running centWave")
    conn <- db_connect_project(project_root, read_only = TRUE)
    run <- DBI::dbGetQuery(
      conn,
      paste(
        "SELECT r.id, r.raw_file_fk, r.parameter_json, rf.raw_file_id, rf.stored_relative_path",
        "FROM raw_processing_runs r JOIN raw_files rf ON rf.id = r.raw_file_fk",
        "WHERE r.processing_run_id = ?"
      ),
      params = list(processing_run_id)
    )
    DBI::dbDisconnect(conn)
    if (nrow(run) != 1L) stop("Cannot find the processing run.", call. = FALSE)
    parameters <- validate_raw_processing_parameters(jsonlite::fromJSON(run$parameter_json[[1L]], simplifyVector = TRUE))
    source_path <- file.path(project_root, run$stored_relative_path[[1L]])
    if (!file.exists(source_path)) stop("The raw file is missing from the project.", call. = FALSE)
    if (!requireNamespace("xcms", quietly = TRUE) || !requireNamespace("MsExperiment", quietly = TRUE)) {
      stop("XCMS peak detection requires xcms and MsExperiment.", call. = FALSE)
    }

    experiment <- suppressWarnings(MsExperiment::readMsExperiment(spectraFiles = source_path))
    centwave <- xcms::CentWaveParam(
      ppm = parameters$ppm,
      peakwidth = c(parameters$peakwidth_min_sec, parameters$peakwidth_max_sec),
      snthresh = parameters$snthresh,
      prefilter = c(parameters$prefilter_scans, parameters$prefilter_intensity),
      mzCenterFun = "wMean", integrate = 1L, mzdiff = -0.001,
      fitgauss = parameters$fitgauss, verboseColumns = TRUE
    )
    processed <- suppressWarnings(xcms::findChromPeaks(experiment, param = centwave))
    xcms_peaks <- xcms::chromPeaks(processed)
    if (is.null(xcms_peaks)) xcms_peaks <- matrix(numeric(), nrow = 0, ncol = 0)
    quality <- if (nrow(xcms_peaks)) raw_peak_quality(xcms_peaks, parameters) else list(status = character(), score = numeric(), width = numeric())
    now <- utc_now()

    ensure_mapped_ion_targets(project_root, run$raw_file_id[[1L]], actor = actor)

    conn <- db_connect_project(project_root)
    write_conn <- conn
    transaction_open <- TRUE
    DBI::dbBegin(conn)
    run_db <- DBI::dbGetQuery(conn, "SELECT id, raw_file_fk FROM raw_processing_runs WHERE processing_run_id = ?", params = list(processing_run_id))
    peak_rows <- data.frame()
    if (nrow(xcms_peaks)) {
      peak_rows <- data.frame(
        detected_peak_id = next_public_ids(conn, "DETECTED_PEAK", nrow(xcms_peaks)),
        processing_run_fk = run_db$id[[1L]], raw_file_fk = run_db$raw_file_fk[[1L]],
        xcms_peak_index = seq_len(nrow(xcms_peaks)), mz = xcms_peaks[, "mz"],
        mz_min = xcms_peaks[, "mzmin"], mz_max = xcms_peaks[, "mzmax"],
        apex_rt_min = xcms_peaks[, "rt"] / 60, rt_min = xcms_peaks[, "rtmin"] / 60,
        rt_max = xcms_peaks[, "rtmax"] / 60, peak_area = xcms_peaks[, "into"],
        baseline_corrected_area = xcms_peaks[, "intb"], apex_intensity = xcms_peaks[, "maxo"],
        signal_to_noise = xcms_peaks[, "sn"], peak_width_sec = quality$width,
        gaussian_fit = if ("egauss" %in% colnames(xcms_peaks)) xcms_peaks[, "egauss"] else NA_real_,
        quality_score = quality$score, quality_status = quality$status, created_at = now,
        stringsAsFactors = FALSE
      )
      DBI::dbAppendTable(conn, "detected_chrom_peaks", peak_rows)
      peak_rows$id <- DBI::dbGetQuery(
        conn,
        "SELECT id FROM detected_chrom_peaks WHERE processing_run_fk = ? ORDER BY xcms_peak_index",
        params = list(run_db$id[[1L]])
      )$id
    }

    targets <- raw_processing_target_rows(conn, run_db$raw_file_fk[[1L]])
    candidates <- match_detected_peaks(peak_rows, targets, parameters)
    if (nrow(candidates)) {
      candidates$candidate_match_id <- next_public_ids(conn, "PEAK_CANDIDATE", nrow(candidates))
      candidates$processing_run_fk <- run_db$id[[1L]]
      candidates$created_at <- now
      candidates <- candidates[, c(
        "candidate_match_id", "processing_run_fk", "mapping_fk", "detected_peak_fk", "ion_target_fk",
        "reference_rt_min", "mass_error_ppm", "rt_error_min", "match_strategy", "candidate_rank",
        "match_score", "created_at"
      )]
      DBI::dbAppendTable(conn, "ion_peak_candidate_matches", candidates)
      candidate_ids <- DBI::dbGetQuery(
        conn,
        paste(
          "SELECT cm.id, cm.candidate_match_id, it.theoretical_mz FROM ion_peak_candidate_matches cm",
          "JOIN ion_targets it ON it.id = cm.ion_target_fk WHERE cm.processing_run_fk = ? ORDER BY cm.id"
        ),
        params = list(run_db$id[[1L]])
      )
      candidates$id <- candidate_ids$id[match(candidates$candidate_match_id, candidate_ids$candidate_match_id)]
      candidates$theoretical_mz <- candidate_ids$theoretical_mz[match(candidates$candidate_match_id, candidate_ids$candidate_match_id)]
    }

    ms2_count <- 0L
    if (nrow(candidates)) {
      handle <- suppressWarnings(mzR::openMSfile(source_path))
      header <- mzR::header(handle)
      mzR::close(handle)
      ms2 <- header[header$msLevel == 2L & is.finite(header$precursorMZ), , drop = FALSE]
      if (nrow(ms2)) {
        ms2$scan_index <- ms2$seqNum
        ms2$retention_time_min <- ms2$retentionTime / 60
        association <- associate_candidate_ms2(candidates, peak_rows, ms2, parameters)
        if (nrow(association$spectra)) {
          spectra <- association$spectra
          source_rows <- data.frame(
            source_spectrum_id = next_public_ids(conn, "SOURCE_MS2", nrow(spectra)),
            processing_run_fk = run_db$id[[1L]], raw_file_fk = run_db$raw_file_fk[[1L]],
            scan_index = spectra$scan_index, native_spectrum_id = spectra$spectrumId,
            precursor_mz = spectra$precursorMZ, precursor_charge = spectra$precursorCharge,
            precursor_intensity = spectra$precursorIntensity, retention_time_min = spectra$retention_time_min,
            collision_energy = spectra$collisionEnergy, total_ion_current = spectra$totIonCurrent,
            base_peak_intensity = spectra$basePeakIntensity, created_at = now, stringsAsFactors = FALSE
          )
          DBI::dbAppendTable(conn, "source_ms2_spectra", source_rows)
          source_ids <- DBI::dbGetQuery(
            conn,
            "SELECT id, scan_index FROM source_ms2_spectra WHERE processing_run_fk = ?",
            params = list(run_db$id[[1L]])
          )
          assoc_rows <- association$associations
          assoc_rows$source_ms2_fk <- source_ids$id[match(assoc_rows$scan_index, source_ids$scan_index)]
          assoc_rows$created_at <- now
          assoc_rows$scan_index <- NULL
          DBI::dbAppendTable(conn, "peak_ms2_associations", assoc_rows)
          ms2_count <- length(unique(assoc_rows$candidate_match_fk))
        }
      }
    }

    DBI::dbExecute(
      conn,
      paste(
        "UPDATE raw_processing_runs SET status = 'completed', xcms_version = ?, r_version = ?,",
        "detected_peak_count = ?, qualified_peak_count = ?, candidate_match_count = ?, candidate_with_ms2_count = ?,",
        "progress_message = 'Peak detection and matching complete', completed_at = ?, updated_at = ? WHERE id = ?"
      ),
      params = list(
        as.character(utils::packageVersion("xcms")), R.version.string, nrow(peak_rows),
        sum(peak_rows$quality_status != "rejected_by_qc"), nrow(candidates), ms2_count, now, now, run_db$id[[1L]]
      )
    )
    DBI::dbExecute(conn, "UPDATE raw_files SET processing_status = 'ready_for_mapping', updated_at = ? WHERE id = ?", params = list(now, run_db$raw_file_fk[[1L]]))
    db_insert_audit(conn, "raw_processing_completed", "raw_processing_run", processing_run_id,
                    list(detected_peaks = nrow(peak_rows), candidates = nrow(candidates), candidates_with_ms2 = ms2_count), actor)
    DBI::dbCommit(conn)
    transaction_open <- FALSE
    DBI::dbDisconnect(conn)
    write_conn <- NULL
    if (isTRUE(warm_caches)) {
      try(warm_raw_file_review_caches(project_root, run$raw_file_id[[1L]]), silent = TRUE)
    }
    list(
      processing_run_id = processing_run_id, raw_file_id = run$raw_file_id[[1L]],
      detected_peaks = nrow(peak_rows), qualified_peaks = sum(peak_rows$quality_status != "rejected_by_qc"),
      candidates = nrow(candidates), candidates_with_ms2 = ms2_count
    )
  }, error = function(e) {
    if (!is.null(write_conn) && DBI::dbIsValid(write_conn)) {
      if (transaction_open) try(DBI::dbRollback(write_conn), silent = TRUE)
      try(DBI::dbDisconnect(write_conn), silent = TRUE)
    }
    try(update_raw_processing_progress(project_root, processing_run_id, "failed", "Peak detection failed", conditionMessage(e)), silent = TRUE)
    stop(e)
  })
}

run_raw_processing_batch <- function(project_root, processing_run_ids, actor = "system") {
  processing_run_ids <- unique(as.character(processing_run_ids))
  results <- vector("list", length(processing_run_ids))
  for (i in seq_along(processing_run_ids)) {
    run_id <- processing_run_ids[[i]]
    results[[i]] <- tryCatch(
      run_raw_file_processing(project_root, run_id, actor = actor, warm_caches = FALSE),
      error = function(e) list(processing_run_id = run_id, error = conditionMessage(e))
    )
  }
  completed_files <- unique(unlist(lapply(results, function(item) item$raw_file_id)))
  completed_files <- completed_files[!is.na(completed_files) & nzchar(completed_files)]
  if (length(completed_files)) {
    try(warm_raw_files_review_caches(project_root, completed_files), silent = TRUE)
  }
  results
}

rematch_current_raw_file <- function(project_root, raw_file_id, actor = "user") {
  parameters <- NULL
  conn <- db_connect_project(project_root, read_only = TRUE)
  run <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT r.id, r.processing_run_id, r.raw_file_fk, r.parameter_json, rf.stored_relative_path",
      "FROM raw_processing_runs r JOIN raw_files rf ON rf.id = r.raw_file_fk",
      "WHERE rf.raw_file_id = ? AND r.is_current = 1 AND r.status = 'completed'"
    ),
    params = list(raw_file_id)
  )
  if (nrow(run) != 1L) {
    DBI::dbDisconnect(conn)
    return(invisible(NULL))
  }
  parameters <- validate_raw_processing_parameters(jsonlite::fromJSON(run$parameter_json[[1L]], simplifyVector = TRUE))
  DBI::dbDisconnect(conn)
  ensure_mapped_ion_targets(project_root, raw_file_id, actor = actor)
  source_path <- file.path(project_root, run$stored_relative_path[[1L]])
  handle <- suppressWarnings(mzR::openMSfile(source_path))
  header <- mzR::header(handle)
  mzR::close(handle)
  ms2 <- header[header$msLevel == 2L & is.finite(header$precursorMZ), , drop = FALSE]
  if (nrow(ms2)) {
    ms2$scan_index <- ms2$seqNum
    ms2$retention_time_min <- ms2$retentionTime / 60
  }

  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  result <- NULL
  DBI::dbWithTransaction(conn, {
    peaks <- DBI::dbGetQuery(conn, "SELECT * FROM detected_chrom_peaks WHERE processing_run_fk = ? ORDER BY xcms_peak_index", params = list(run$id[[1L]]))
    DBI::dbExecute(conn, "DELETE FROM source_ms2_spectra WHERE processing_run_fk = ?", params = list(run$id[[1L]]))
    DBI::dbExecute(conn, "DELETE FROM ion_peak_candidate_matches WHERE processing_run_fk = ?", params = list(run$id[[1L]]))
    targets <- raw_processing_target_rows(conn, run$raw_file_fk[[1L]])
    candidates <- match_detected_peaks(peaks, targets, parameters)
    if (nrow(candidates)) {
      candidates$candidate_match_id <- next_public_ids(conn, "PEAK_CANDIDATE", nrow(candidates))
      candidates$processing_run_fk <- run$id[[1L]]
      candidates$created_at <- now
      insert_candidates <- candidates[, c(
        "candidate_match_id", "processing_run_fk", "mapping_fk", "detected_peak_fk", "ion_target_fk",
        "reference_rt_min", "mass_error_ppm", "rt_error_min", "match_strategy", "candidate_rank",
        "match_score", "created_at"
      )]
      DBI::dbAppendTable(conn, "ion_peak_candidate_matches", insert_candidates)
      candidate_ids <- DBI::dbGetQuery(
        conn,
        paste(
          "SELECT cm.id, cm.candidate_match_id, it.theoretical_mz FROM ion_peak_candidate_matches cm",
          "JOIN ion_targets it ON it.id = cm.ion_target_fk WHERE cm.processing_run_fk = ?"
        ),
        params = list(run$id[[1L]])
      )
      candidates$id <- candidate_ids$id[match(candidates$candidate_match_id, candidate_ids$candidate_match_id)]
      candidates$theoretical_mz <- candidate_ids$theoretical_mz[match(candidates$candidate_match_id, candidate_ids$candidate_match_id)]
    }
    ms2_count <- 0L
    if (nrow(candidates) && nrow(ms2)) {
      association <- associate_candidate_ms2(candidates, peaks, ms2, parameters)
      if (nrow(association$spectra)) {
        spectra <- association$spectra
        source_rows <- data.frame(
          source_spectrum_id = next_public_ids(conn, "SOURCE_MS2", nrow(spectra)),
          processing_run_fk = run$id[[1L]], raw_file_fk = run$raw_file_fk[[1L]],
          scan_index = spectra$scan_index, native_spectrum_id = spectra$spectrumId,
          precursor_mz = spectra$precursorMZ, precursor_charge = spectra$precursorCharge,
          precursor_intensity = spectra$precursorIntensity, retention_time_min = spectra$retention_time_min,
          collision_energy = spectra$collisionEnergy, total_ion_current = spectra$totIonCurrent,
          base_peak_intensity = spectra$basePeakIntensity, created_at = now, stringsAsFactors = FALSE
        )
        DBI::dbAppendTable(conn, "source_ms2_spectra", source_rows)
        source_ids <- DBI::dbGetQuery(conn, "SELECT id, scan_index FROM source_ms2_spectra WHERE processing_run_fk = ?", params = list(run$id[[1L]]))
        assoc_rows <- association$associations
        assoc_rows$source_ms2_fk <- source_ids$id[match(assoc_rows$scan_index, source_ids$scan_index)]
        assoc_rows$created_at <- now
        assoc_rows$scan_index <- NULL
        DBI::dbAppendTable(conn, "peak_ms2_associations", assoc_rows)
        ms2_count <- length(unique(assoc_rows$candidate_match_fk))
      }
    }
    DBI::dbExecute(
      conn,
      paste(
        "UPDATE raw_processing_runs SET candidate_match_count = ?, candidate_with_ms2_count = ?,",
        "progress_message = 'Mapping updated and rematched', updated_at = ? WHERE id = ?"
      ),
      params = list(nrow(candidates), ms2_count, now, run$id[[1L]])
    )
    db_insert_audit(conn, "raw_candidates_rematched", "raw_processing_run", run$processing_run_id[[1L]],
                    list(raw_file_id = raw_file_id, candidates = nrow(candidates), candidates_with_ms2 = ms2_count), actor)
    result <- list(candidates = nrow(candidates), candidates_with_ms2 = ms2_count)
  })
  try(warm_raw_file_review_caches(project_root, raw_file_id), silent = TRUE)
  result
}

raw_processing_workspace <- function(project_root) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  files <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT rf.raw_file_id, rf.original_file_name, rf.sample_name, rf.sample_group, rf.ion_mode,",
      "COUNT(DISTINCT CASE WHEN m.deleted_at IS NULL THEN m.compound_fk END) AS mapped_compounds,",
      "r.processing_run_id, r.status AS run_status, r.detected_peak_count, r.qualified_peak_count,",
      "r.candidate_match_count, r.candidate_with_ms2_count, r.progress_message, r.error_message, r.updated_at AS run_updated_at",
      "FROM raw_files rf",
      "LEFT JOIN raw_file_compound_mappings m ON m.raw_file_fk = rf.id",
      "LEFT JOIN raw_processing_runs r ON r.raw_file_fk = rf.id AND r.is_current = 1",
      "WHERE rf.project_fk = 1 AND rf.deleted_at IS NULL",
      "GROUP BY rf.id, r.id ORDER BY rf.imported_at DESC, rf.id DESC"
    )
  )
  candidates <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT rf.raw_file_id, c.compound_id, c.preferred_name, c.uploaded_name,",
      "COUNT(DISTINCT it.id) AS ion_target_count,",
      "COUNT(DISTINCT cm.id) AS matched_peak_count,",
      "COUNT(DISTINCT a.source_ms2_fk) AS ms2_count",
      "FROM raw_processing_runs r",
      "JOIN raw_files rf ON rf.id = r.raw_file_fk",
      "JOIN raw_file_compound_mappings m ON m.raw_file_fk = rf.id AND m.deleted_at IS NULL",
      "JOIN compounds c ON c.id = m.compound_fk",
      "JOIN ion_targets it ON it.compound_fk = c.id AND it.ion_mode = rf.ion_mode AND it.deleted_at IS NULL",
      "LEFT JOIN ion_peak_candidate_matches cm ON cm.processing_run_fk = r.id AND cm.mapping_fk = m.id AND cm.ion_target_fk = it.id",
      "LEFT JOIN peak_ms2_associations a ON a.candidate_match_fk = cm.id",
      "WHERE r.is_current = 1 AND r.status = 'completed'",
      "GROUP BY rf.raw_file_id, c.compound_id, c.preferred_name, c.uploaded_name",
      "ORDER BY rf.raw_file_id, c.preferred_name"
    )
  )
  list(files = files, candidates = candidates)
}
