rt_validate_calibration_model <- function(calibration_model) {
  model <- trim_to_null(calibration_model)
  if (is.null(model) || !model %in% c("shift", "linear", "piecewise_linear")) {
    stop("Select a calibration model.", call. = FALSE)
  }
  model
}

fit_rt_calibration <- function(observed, reference, type = NULL) {
  type <- rt_validate_calibration_model(type)
  observed <- as.numeric(observed)
  reference <- as.numeric(reference)
  keep <- is.finite(observed) & is.finite(reference)
  observed <- observed[keep]
  reference <- reference[keep]
  if (!length(observed) || length(observed) != length(reference)) {
    stop("Internal-standard calibration needs paired observed RT and reference RT.", call. = FALSE)
  }
  if (any(duplicated(round(observed, 6)))) {
    stop("Internal-standard observed RT values are duplicated, so a calibration model cannot be built.", call. = FALSE)
  }
  ord <- order(observed)
  observed <- observed[ord]
  reference <- reference[ord]
  n <- length(observed)
  if (identical(type, "shift")) {
    return(list(
      type = "shift", shift = mean(reference - observed),
      observed = observed, reference = reference
    ))
  }
  if (identical(type, "linear")) {
    if (n < 2L) stop("Linear calibration needs at least 2 internal standards.", call. = FALSE)
    if (n == 2L) {
      slope <- (reference[[2L]] - reference[[1L]]) / (observed[[2L]] - observed[[1L]])
      intercept <- reference[[1L]] - slope * observed[[1L]]
    } else {
      fit <- stats::lm(reference ~ observed)
      slope <- unname(stats::coef(fit)[["observed"]])
      intercept <- unname(stats::coef(fit)[["(Intercept)"]])
    }
    return(list(
      type = "linear", slope = slope, intercept = intercept,
      observed = observed, reference = reference
    ))
  }
  if (n < 3L) stop("Piecewise linear needs at least 3 internal standards.", call. = FALSE)
  list(type = "piecewise_linear", observed = observed, reference = reference)
}

apply_rt_calibration <- function(x, model) {
  x <- as.numeric(x)
  if (!length(x)) return(numeric())
  if (identical(model$type, "shift")) return(x + model$shift)
  if (identical(model$type, "linear")) return(model$slope * x + model$intercept)
  if (!identical(model$type, "piecewise_linear")) stop("Unknown RT calibration model.", call. = FALSE)
  o <- model$observed
  r <- model$reference
  vapply(x, function(xi) {
    if (!is.finite(xi)) return(NA_real_)
    if (xi <= o[[1L]]) {
      slope <- (r[[2L]] - r[[1L]]) / (o[[2L]] - o[[1L]])
      return(r[[1L]] + slope * (xi - o[[1L]]))
    }
    n <- length(o)
    if (xi >= o[[n]]) {
      slope <- (r[[n]] - r[[n - 1L]]) / (o[[n]] - o[[n - 1L]])
      return(r[[n]] + slope * (xi - o[[n]]))
    }
    i <- max(which(o <= xi))
    slope <- (r[[i + 1L]] - r[[i]]) / (o[[i + 1L]] - o[[i]])
    r[[i]] + slope * (xi - o[[i]])
  }, numeric(1L))
}

rt_scope_ion_mode <- function(project_root, ion_mode = NULL) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  shared <- isTRUE(as.logical(db_get_active_method(conn)$lc_shared_across_ion_modes[[1L]]))
  if (shared) return("both")
  if (is.null(ion_mode) || !nzchar(trimws(as.character(ion_mode)))) {
    stop("Specify the ion mode.", call. = FALSE)
  }
  match.arg(ion_mode, c("positive", "negative"))
}

rt_resolved_reference_rt <- function(values, compound_name) {
  finite <- unique(as.numeric(values)[is.finite(as.numeric(values))])
  if (length(finite) > 1L) {
    stop("Positive and negative reference RT do not match: ", compound_name, call. = FALSE)
  }
  if (length(finite) == 1L) finite[[1L]] else NA_real_
}

rt_resolve_import_batch_fk <- function(conn, import_batch_id) {
  batch_id <- trim_to_null(import_batch_id)
  if (is.null(batch_id)) stop("Specify the raw-file import batch.", call. = FALSE)
  batch <- DBI::dbGetQuery(
    conn,
    "SELECT id FROM import_batches WHERE batch_id = ? AND batch_type = 'raw_files' AND deleted_at IS NULL",
    params = list(batch_id)
  )
  if (nrow(batch) != 1L) stop("Cannot find the matching raw-file import batch.", call. = FALSE)
  batch$id[[1L]]
}

rt_accepted_observations <- function(project_root, ion_mode, import_batch_id) {
  scope <- rt_scope_ion_mode(project_root, ion_mode)
  batch_id <- trim_to_null(import_batch_id)
  if (is.null(batch_id)) stop("Specify the raw-file import batch.", call. = FALSE)
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  method_id <- db_get_active_method(conn)$id[[1L]]
  mode_clause <- if (identical(scope, "both")) "" else "AND it.ion_mode = ?"
  sql <- paste(
    "SELECT c.id AS compound_fk, c.compound_id, c.preferred_name, c.uploaded_name, it.adduct,",
    "dp.apex_rt_min AS observed_rt_min, rr.reference_rt_min, rf.sample_name, cm.candidate_match_id,",
    "CASE WHEN istd.id IS NOT NULL AND istd.enabled = 1 THEN 1 ELSE 0 END AS is_internal_standard",
    "FROM eic_candidate_reviews cr",
    "JOIN ion_peak_candidate_matches cm ON cm.id = cr.candidate_match_fk",
    "JOIN detected_chrom_peaks dp ON dp.id = cm.detected_peak_fk",
    "JOIN ion_targets it ON it.id = cm.ion_target_fk", mode_clause,
    "JOIN compounds c ON c.id = it.compound_fk",
    "JOIN raw_processing_runs r ON r.id = cm.processing_run_fk AND r.is_current = 1 AND r.status = 'completed'",
    "JOIN raw_files rf ON rf.id = r.raw_file_fk",
    "JOIN import_batches ib ON ib.id = rf.import_batch_fk AND ib.batch_id = ?",
    "LEFT JOIN reference_retention_times rr ON rr.compound_fk = c.id AND rr.method_config_fk = ? AND rr.ion_mode = it.ion_mode AND rr.deleted_at IS NULL",
    "LEFT JOIN rt_internal_standards istd ON istd.compound_fk = c.id AND istd.ion_mode = ? AND istd.deleted_at IS NULL",
    "WHERE cr.decision = 'accepted'",
    "ORDER BY c.preferred_name COLLATE NOCASE, dp.apex_rt_min"
  )
  params <- list()
  if (!identical(scope, "both")) params <- c(params, list(scope))
  params <- c(params, list(batch_id, method_id, scope))
  DBI::dbGetQuery(conn, sql, params = params)
}

save_rt_internal_standards <- function(project_root, ion_mode, compound_ids, actor = "user") {
  scope <- rt_scope_ion_mode(project_root, ion_mode)
  compound_ids <- unique(as.character(compound_ids %||% character()))
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    selected <- data.frame()
    if (length(compound_ids)) {
      placeholders <- paste(rep("?", length(compound_ids)), collapse = ",")
      selected <- DBI::dbGetQuery(
        conn,
        paste0("SELECT id, compound_id FROM compounds WHERE deleted_at IS NULL AND compound_id IN (", placeholders, ")"),
        params = as.list(compound_ids)
      )
      missing <- setdiff(compound_ids, selected$compound_id)
      if (length(missing)) stop("Cannot find internal-standard compound: ", paste(missing, collapse = ", "), call. = FALSE)
    }
    DBI::dbExecute(
      conn,
      "UPDATE rt_internal_standards SET enabled = 0, updated_at = ? WHERE ion_mode = ? AND deleted_at IS NULL",
      params = list(now, scope)
    )
    if (nrow(selected)) {
      for (i in seq_len(nrow(selected))) {
        existing <- DBI::dbGetQuery(
          conn,
          "SELECT id FROM rt_internal_standards WHERE compound_fk = ? AND ion_mode = ?",
          params = list(selected$id[[i]], scope)
        )
        if (nrow(existing)) {
          DBI::dbExecute(
            conn,
            "UPDATE rt_internal_standards SET enabled = 1, deleted_at = NULL, updated_at = ? WHERE id = ?",
            params = list(now, existing$id[[1L]])
          )
        } else {
          DBI::dbExecute(
            conn,
            "INSERT INTO rt_internal_standards(compound_fk, ion_mode, enabled, created_at, updated_at) VALUES (?, ?, 1, ?, ?)",
            params = list(selected$id[[i]], scope, now, now)
          )
        }
      }
    }
    db_insert_audit(conn, "rt_internal_standards_saved", "rt_internal_standard", scope,
                    list(compound_ids = compound_ids), actor)
  })
  invisible(compound_ids)
}

save_rt_reference_rts <- function(project_root, ion_mode, rt_by_compound_id, actor = "user") {
  scope <- rt_scope_ion_mode(project_root, ion_mode)
  if (is.null(rt_by_compound_id) || !length(rt_by_compound_id)) {
    return(invisible(character()))
  }
  compound_ids <- names(rt_by_compound_id)
  if (is.null(compound_ids) || any(!nzchar(trimws(as.character(compound_ids))))) {
    stop("reference RT must be named by compound_id.", call. = FALSE)
  }
  compound_ids <- unique(as.character(compound_ids))
  values <- as.numeric(unlist(rt_by_compound_id[compound_ids], use.names = FALSE))
  names(values) <- compound_ids
  modes <- if (identical(scope, "both")) c("positive", "negative") else scope
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  method <- db_get_active_method(conn)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    placeholders <- paste(rep("?", length(compound_ids)), collapse = ",")
    selected <- DBI::dbGetQuery(
      conn,
      paste0("SELECT id, compound_id FROM compounds WHERE deleted_at IS NULL AND compound_id IN (", placeholders, ")"),
      params = as.list(compound_ids)
    )
    missing <- setdiff(compound_ids, selected$compound_id)
    if (length(missing)) stop("Cannot find compound: ", paste(missing, collapse = ", "), call. = FALSE)
    for (i in seq_len(nrow(selected))) {
      cid <- selected$compound_id[[i]]
      rt <- values[[cid]]
      if (!is.finite(rt) || rt < 0) stop("reference RT must be a number ≥ 0: ", cid, call. = FALSE)
      for (mode in modes) {
        outcome <- db_upsert_reference_rt(conn, selected$id[[i]], method$id[[1L]], mode, rt, now)
        if (outcome$action != "unchanged") {
          db_insert_audit(
            conn, paste0("reference_rt_", outcome$action), "reference_retention_time",
            outcome$reference_rt_id,
            list(compound_id = cid, ion_mode = mode, reference_rt_min = rt),
            actor
          )
        }
      }
    }
    db_insert_audit(
      conn, "rt_reference_rts_saved", "reference_retention_time", scope,
      list(compound_ids = compound_ids, ion_mode = scope), actor
    )
  })
  invisible(compound_ids)
}

run_rt_processing <- function(project_root, import_batch_id, ion_mode = NULL, calibration_model = NULL, actor = "user") {
  calibration_model <- rt_validate_calibration_model(calibration_model)
  scope <- rt_scope_ion_mode(project_root, ion_mode)
  observations <- rt_accepted_observations(project_root, ion_mode, import_batch_id)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch_fk <- rt_resolve_import_batch_fk(conn, import_batch_id)
  if (!nrow(observations)) stop("This batch has no accepted EIC peaks.", call. = FALSE)
  enabled <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT c.id AS compound_fk, c.compound_id, c.preferred_name, c.uploaded_name FROM rt_internal_standards istd",
      "JOIN compounds c ON c.id = istd.compound_fk",
      "WHERE istd.ion_mode = ? AND istd.enabled = 1 AND istd.deleted_at IS NULL AND c.deleted_at IS NULL"
    ),
    params = list(scope)
  )
  remaining <- enabled[enabled$compound_id %in% observations$compound_id, , drop = FALSE]
  if (!nrow(remaining)) stop("This batch did not detect any enabled internal standard.", call. = FALSE)
  is_obs <- observations[observations$compound_id %in% remaining$compound_id, , drop = FALSE]
  is_points <- do.call(rbind, lapply(split(is_obs, is_obs$compound_id), function(x) {
    observed <- x$observed_rt_min[is.finite(x$observed_rt_min)]
    data.frame(
      compound_fk = x$compound_fk[[1L]],
      compound_id = x$compound_id[[1L]],
      preferred_name = x$preferred_name[[1L]],
      observed_rt_min = if (length(observed)) mean(observed) else NA_real_,
      reference_rt_min = rt_resolved_reference_rt(x$reference_rt_min, x$preferred_name[[1L]]),
      stringsAsFactors = FALSE
    )
  }))
  if (any(!is.finite(is_points$reference_rt_min))) {
    bad <- is_points$preferred_name[!is.finite(is_points$reference_rt_min)]
    stop("Internal standard is missing reference RT: ", paste(bad, collapse = ", "), call. = FALSE)
  }
  model <- fit_rt_calibration(is_points$observed_rt_min, is_points$reference_rt_min, calibration_model)
  unified <- do.call(rbind, lapply(split(observations, observations$compound_id), function(x) {
    observed <- x$observed_rt_min[is.finite(x$observed_rt_min)]
    observed_mean <- if (length(observed)) mean(observed) else NA_real_
    data.frame(
      compound_fk = x$compound_fk[[1L]],
      compound_id = x$compound_id[[1L]],
      preferred_name = x$preferred_name[[1L]],
      reference_rt_min = rt_resolved_reference_rt(x$reference_rt_min, x$preferred_name[[1L]]),
      observed_rt_mean_min = observed_mean,
      unified_rt_min = if (is.finite(observed_mean)) apply_rt_calibration(observed_mean, model) else NA_real_,
      observation_count = length(observed),
      rt_sd_min = if (length(observed) > 1L) stats::sd(observed) else NA_real_,
      is_internal_standard = as.integer(any(x$is_internal_standard == 1L)),
      stringsAsFactors = FALSE
    )
  }))
  now <- utc_now()
  run_id <- NULL
  DBI::dbWithTransaction(conn, {
    DBI::dbExecute(
      conn,
      "UPDATE rt_processing_runs SET is_current = 0, updated_at = ? WHERE import_batch_fk = ? AND ion_mode = ? AND is_current = 1",
      params = list(now, batch_fk, scope)
    )
    run_id <- next_public_id(conn, "RT_PROCESSING_RUN")
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO rt_processing_runs(",
        "rt_processing_run_id, project_fk, import_batch_fk, ion_mode, status, is_current, calibration_type, is_count, analyte_count,",
        "parameter_json, created_by, created_at, completed_at, updated_at)",
        "VALUES (?, 1, ?, ?, 'completed', 1, ?, ?, ?, ?, ?, ?, ?, ?)"
      ),
      params = list(
        run_id, batch_fk, scope, model$type, nrow(is_points),
        sum(unified$is_internal_standard == 0L),
        as.character(jsonlite::toJSON(
          list(internal_standards = is_points$compound_id, model_type = model$type, import_batch_id = import_batch_id),
          auto_unbox = TRUE
        )),
        actor, now, now, now
      )
    )
    run_fk <- DBI::dbGetQuery(conn, "SELECT id FROM rt_processing_runs WHERE rt_processing_run_id = ?", params = list(run_id))$id[[1L]]
    is_points$corrected <- apply_rt_calibration(is_points$observed_rt_min, model)
    for (i in seq_len(nrow(is_points))) {
      DBI::dbExecute(
        conn,
        paste(
          "INSERT INTO rt_calibration_points(processing_run_fk, compound_fk, reference_rt_min, observed_rt_min, residual_min, created_at)",
          "VALUES (?, ?, ?, ?, ?, ?)"
        ),
        params = list(
          run_fk, is_points$compound_fk[[i]], is_points$reference_rt_min[[i]], is_points$observed_rt_min[[i]],
          is_points$corrected[[i]] - is_points$reference_rt_min[[i]], now
        )
      )
    }
    unified_ids <- next_public_ids(conn, "UNIFIED_RT", nrow(unified))
    for (i in seq_len(nrow(unified))) {
      DBI::dbExecute(
        conn,
        paste(
          "INSERT INTO unified_retention_times(",
          "unified_rt_id, processing_run_fk, compound_fk, ion_mode, reference_rt_min, observed_rt_mean_min,",
          "unified_rt_min, observation_count, rt_sd_min, is_internal_standard, created_at)",
          "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
        ),
        params = list(
          unified_ids[[i]], run_fk, unified$compound_fk[[i]], scope, unified$reference_rt_min[[i]],
          unified$observed_rt_mean_min[[i]], unified$unified_rt_min[[i]], unified$observation_count[[i]],
          unified$rt_sd_min[[i]], unified$is_internal_standard[[i]], now
        )
      )
    }
    db_insert_audit(
      conn, "rt_processing_completed", "rt_processing_run", run_id,
      list(ion_mode = scope, import_batch_id = import_batch_id, calibration_type = model$type, compound_count = nrow(unified)),
      actor
    )
  })
  list(
    rt_processing_run_id = run_id, calibration_type = model$type,
    is_count = nrow(is_points), analyte_count = sum(unified$is_internal_standard == 0L)
  )
}

run_rt_identity <- function(project_root, import_batch_id, ion_mode = NULL, actor = "user") {
  scope <- rt_scope_ion_mode(project_root, ion_mode)
  observations <- rt_accepted_observations(project_root, ion_mode, import_batch_id)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch_fk <- rt_resolve_import_batch_fk(conn, import_batch_id)
  if (!nrow(observations)) stop("This batch has no accepted EIC peaks.", call. = FALSE)
  unified <- do.call(rbind, lapply(split(observations, observations$compound_id), function(x) {
    observed <- x$observed_rt_min[is.finite(x$observed_rt_min)]
    observed_mean <- if (length(observed)) mean(observed) else NA_real_
    data.frame(
      compound_fk = x$compound_fk[[1L]],
      compound_id = x$compound_id[[1L]],
      preferred_name = x$preferred_name[[1L]],
      reference_rt_min = rt_resolved_reference_rt(x$reference_rt_min, x$preferred_name[[1L]]),
      observed_rt_mean_min = observed_mean,
      unified_rt_min = observed_mean,
      observation_count = length(observed),
      rt_sd_min = if (length(observed) > 1L) stats::sd(observed) else NA_real_,
      is_internal_standard = as.integer(any(x$is_internal_standard == 1L)),
      stringsAsFactors = FALSE
    )
  }))
  now <- utc_now()
  run_id <- NULL
  DBI::dbWithTransaction(conn, {
    DBI::dbExecute(
      conn,
      "UPDATE rt_processing_runs SET is_current = 0, updated_at = ? WHERE import_batch_fk = ? AND ion_mode = ? AND is_current = 1",
      params = list(now, batch_fk, scope)
    )
    run_id <- next_public_id(conn, "RT_PROCESSING_RUN")
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO rt_processing_runs(",
        "rt_processing_run_id, project_fk, import_batch_fk, ion_mode, status, is_current, calibration_type, is_count, analyte_count,",
        "parameter_json, created_by, created_at, completed_at, updated_at)",
        "VALUES (?, 1, ?, ?, 'completed', 1, 'identity', 0, ?, ?, ?, ?, ?, ?)"
      ),
      params = list(
        run_id, batch_fk, scope, sum(unified$is_internal_standard == 0L),
        as.character(jsonlite::toJSON(
          list(internal_standards = character(), model_type = "identity", import_batch_id = import_batch_id),
          auto_unbox = TRUE
        )),
        actor, now, now, now
      )
    )
    run_fk <- DBI::dbGetQuery(conn, "SELECT id FROM rt_processing_runs WHERE rt_processing_run_id = ?", params = list(run_id))$id[[1L]]
    unified_ids <- next_public_ids(conn, "UNIFIED_RT", nrow(unified))
    for (i in seq_len(nrow(unified))) {
      DBI::dbExecute(
        conn,
        paste(
          "INSERT INTO unified_retention_times(",
          "unified_rt_id, processing_run_fk, compound_fk, ion_mode, reference_rt_min, observed_rt_mean_min,",
          "unified_rt_min, observation_count, rt_sd_min, is_internal_standard, created_at)",
          "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
        ),
        params = list(
          unified_ids[[i]], run_fk, unified$compound_fk[[i]], scope, unified$reference_rt_min[[i]],
          unified$observed_rt_mean_min[[i]], unified$unified_rt_min[[i]], unified$observation_count[[i]],
          unified$rt_sd_min[[i]], unified$is_internal_standard[[i]], now
        )
      )
    }
    db_insert_audit(
      conn, "rt_processing_completed", "rt_processing_run", run_id,
      list(ion_mode = scope, import_batch_id = import_batch_id, calibration_type = "identity", compound_count = nrow(unified)),
      actor
    )
  })
  list(
    rt_processing_run_id = run_id, calibration_type = "identity",
    is_count = 0L, analyte_count = sum(unified$is_internal_standard == 0L)
  )
}

rt_processing_result <- function(project_root, ion_mode, import_batch_id) {
  scope <- rt_scope_ion_mode(project_root, ion_mode)
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  batch_fk <- rt_resolve_import_batch_fk(conn, import_batch_id)
  run <- DBI::dbGetQuery(
    conn,
    "SELECT * FROM rt_processing_runs WHERE import_batch_fk = ? AND ion_mode = ? AND is_current = 1 ORDER BY id DESC LIMIT 1",
    params = list(batch_fk, scope)
  )
  observations <- rt_accepted_observations(project_root, ion_mode, import_batch_id)
  if (!nrow(run)) {
    return(list(
      run = run,
      calibration = data.frame(),
      unified = data.frame(),
      observations = observations
    ))
  }
  calibration <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT p.reference_rt_min, p.observed_rt_min, p.residual_min, c.compound_id, c.preferred_name, c.uploaded_name",
      "FROM rt_calibration_points p JOIN compounds c ON c.id = p.compound_fk",
      "WHERE p.processing_run_fk = ? ORDER BY p.observed_rt_min"
    ),
    params = list(run$id[[1L]])
  )
  unified <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT u.unified_rt_id, c.compound_id, c.preferred_name, c.uploaded_name, u.reference_rt_min, u.observed_rt_mean_min,",
      "u.unified_rt_min, u.observation_count, u.rt_sd_min, u.is_internal_standard",
      "FROM unified_retention_times u JOIN compounds c ON c.id = u.compound_fk",
      "WHERE u.processing_run_fk = ? ORDER BY u.unified_rt_min, c.preferred_name COLLATE NOCASE"
    ),
    params = list(run$id[[1L]])
  )
  list(run = run, calibration = calibration, unified = unified, observations = observations)
}

lookup_current_unified_rt <- function(conn, compound_fk, ion_mode) {
  row <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT u.unified_rt_min",
      "FROM unified_retention_times u",
      "JOIN rt_processing_runs r ON r.id = u.processing_run_fk",
      "JOIN import_batches ib ON ib.id = r.import_batch_fk",
      "JOIN method_configs mc ON mc.status = 'active'",
      "WHERE u.compound_fk = ?",
      "AND r.is_current = 1 AND r.status = 'completed'",
      "AND (",
      "  (mc.lc_shared_across_ion_modes = 1 AND u.ion_mode = 'both')",
      "  OR (mc.lc_shared_across_ion_modes = 0 AND u.ion_mode = ?)",
      ")",
      "ORDER BY ib.created_at DESC, r.completed_at DESC",
      "LIMIT 1"
    ),
    params = list(compound_fk, ion_mode)
  )
  if (!nrow(row) || !is.finite(row$unified_rt_min[[1L]])) NA_real_ else row$unified_rt_min[[1L]]
}

current_unified_rt <- function(project_root, compound_fk, ion_mode) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  lookup_current_unified_rt(conn, compound_fk, ion_mode)
}

rt_compound_summaries <- function(project_root, ion_mode, import_batch_id) {
  observations <- rt_accepted_observations(project_root, ion_mode, import_batch_id)
  empty <- data.frame(
    compound_id = character(), preferred_name = character(), uploaded_name = character(), adducts = character(),
    observed_rt_mean_min = numeric(), reference_rt_min = numeric(),
    observation_count = integer(), is_internal_standard = integer(),
    observed_rt_min_min = numeric(), observed_rt_max_min = numeric(),
    delta_rt_min = numeric(), stringsAsFactors = FALSE
  )
  if (!nrow(observations)) return(empty)
  do.call(rbind, lapply(split(observations, observations$compound_id), function(x) {
    ref <- rt_resolved_reference_rt(x$reference_rt_min, x$preferred_name[[1L]])
    observed_vals <- x$observed_rt_min[is.finite(x$observed_rt_min)]
    observed <- if (length(observed_vals)) mean(observed_vals) else NA_real_
    data.frame(
      compound_id = x$compound_id[[1L]],
      preferred_name = x$preferred_name[[1L]],
      uploaded_name = x$uploaded_name[[1L]],
      adducts = paste(unique(x$adduct), collapse = ", "),
      observed_rt_mean_min = observed,
      reference_rt_min = ref,
      observation_count = nrow(x),
      is_internal_standard = as.integer(any(x$is_internal_standard == 1L)),
      observed_rt_min_min = if (length(observed_vals)) min(observed_vals) else NA_real_,
      observed_rt_max_min = if (length(observed_vals)) max(observed_vals) else NA_real_,
      delta_rt_min = if (is.finite(ref) && is.finite(observed)) observed - ref else NA_real_,
      stringsAsFactors = FALSE
    )
  }))
}
