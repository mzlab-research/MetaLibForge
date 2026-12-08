default_method_adducts <- function(ion_mode) {
  ion_mode <- match.arg(ion_mode, c("positive", "negative"))
  if (identical(ion_mode, "positive")) "[M+H]+" else "[M-H]-"
}

method_adducts <- function(ms_row) {
  if (is.null(ms_row) || (is.data.frame(ms_row) && !nrow(ms_row))) return(character())
  raw <- if (is.list(ms_row) && !is.data.frame(ms_row)) ms_row$adducts %||% ms_row$adducts_json else ms_row$adducts_json[[1L]]
  if (is.null(raw) || (length(raw) == 1L && (is.na(raw) || !nzchar(as.character(raw))))) return(character())
  parsed <- tryCatch(jsonlite::fromJSON(as.character(raw)), error = function(e) NULL)
  if (!is.null(parsed)) return(unname(as.character(parsed)))
  if (is.character(raw)) {
    values <- unname(as.character(raw))
    return(values[nzchar(values)])
  }
  character()
}

validate_method_adducts <- function(ion_mode, adducts) {
  allowed <- rownames(ion_target_adduct_catalog(ion_mode))
  adducts <- unique(trimws(as.character(adducts %||% character())))
  adducts <- adducts[nzchar(adducts)]
  if (!length(adducts)) stop("Each enabled ion mode must have at least one adduct.", call. = FALSE)
  unknown <- setdiff(adducts, allowed)
  if (length(unknown)) stop("Unsupported adduct: ", paste(unknown, collapse = ", "), call. = FALSE)
  adducts
}

default_method_config <- function() {
  list(
    column_manufacturer = NULL,
    column_name = NULL,
    column_chemistry = NULL,
    column_length_mm = NULL,
    column_internal_diameter_mm = NULL,
    particle_size_um = NULL,
    column_temperature_c = NULL,
    mobile_phase_a = NULL,
    mobile_phase_b = NULL,
    flow_rate_ml_min = NULL,
    injection_volume_ul = NULL,
    runtime_min = NULL,
    notes = NULL,
    lc_shared_across_ion_modes = 0
  )
}

default_ms_method <- function(ion_mode) {
  list(
    ion_mode = ion_mode,
    instrument_manufacturer = NULL,
    instrument_model = NULL,
    acquisition_type = NULL,
    ms1_min_mz = NULL,
    ms1_max_mz = NULL,
    ms2_min_mz = NULL,
    ms2_max_mz = NULL,
    ms1_resolution = NULL,
    ms2_resolution = NULL,
    collision_energy = NULL,
    isolation_window_mz = NULL,
    source_parameters_json = NULL,
    method_file_name = NULL,
    method_file_checksum = NULL,
    notes = NULL,
    adducts = default_method_adducts(ion_mode)
  )
}

lc_method_field_names <- function() {
  c(
    "column_manufacturer", "column_name", "column_chemistry",
    "column_length_mm", "column_internal_diameter_mm", "particle_size_um",
    "column_temperature_c", "mobile_phase_a", "mobile_phase_b",
    "flow_rate_ml_min", "injection_volume_ul", "runtime_min", "notes"
  )
}

ms_polarity_copy_fields <- function() {
  c(
    "instrument_manufacturer", "instrument_model", "acquisition_type",
    "ms1_min_mz", "ms1_max_mz", "ms2_min_mz", "ms2_max_mz",
    "ms1_resolution", "ms2_resolution", "collision_energy",
    "isolation_window_mz", "source_parameters_json", "notes"
  )
}

copy_polarity_method <- function(methods, from_mode, to_mode, fields = NULL) {
  from_mode <- match.arg(from_mode, c("positive", "negative"))
  to_mode <- match.arg(to_mode, c("positive", "negative"))
  from <- methods[[from_mode]]
  if (is.null(from) || (is.data.frame(from) && !nrow(from))) {
    stop("Cannot copy an empty ", from_mode, " method.", call. = FALSE)
  }
  to <- methods[[to_mode]]
  skip <- c("id", "method_config_fk", "ion_mode", "created_at", "updated_at", "adducts", "adducts_json")
  available <- names(from)
  if (is.null(fields)) {
    fields <- setdiff(available, skip)
  } else {
    fields <- intersect(setdiff(as.character(fields), skip), available)
  }
  if (is.data.frame(from)) {
    if (is.null(to) || (is.data.frame(to) && !nrow(to))) {
      to <- from
      if ("ion_mode" %in% names(to)) to$ion_mode <- to_mode
    }
    for (field in fields) to[[field]] <- from[[field]]
  } else {
    if (is.null(to)) to <- from
    for (field in fields) to[[field]] <- from[[field]]
    if ("ion_mode" %in% names(to)) to$ion_mode <- to_mode
  }
  methods[[to_mode]] <- to
  methods
}

normalize_lc_method <- function(method) {
  method <- utils::modifyList(default_method_config(), method %||% list(), keep.null = TRUE)
  method$column_length_mm <- safe_scalar_numeric(method$column_length_mm, "Column length", min = .Machine$double.eps, allow_null = TRUE)
  method$column_internal_diameter_mm <- safe_scalar_numeric(method$column_internal_diameter_mm, "Column I.D.", min = .Machine$double.eps, allow_null = TRUE)
  method$particle_size_um <- safe_scalar_numeric(method$particle_size_um, "Particle size", min = .Machine$double.eps, allow_null = TRUE)
  method$column_temperature_c <- safe_scalar_numeric(method$column_temperature_c, "Column temp", min = -100, max = 200, allow_null = TRUE)
  method$flow_rate_ml_min <- safe_scalar_numeric(method$flow_rate_ml_min, "Flow", min = .Machine$double.eps, allow_null = TRUE)
  method$injection_volume_ul <- safe_scalar_numeric(method$injection_volume_ul, "Injection volume", min = 0, allow_null = TRUE)
  method$runtime_min <- safe_scalar_numeric(method$runtime_min, "Runtime", min = .Machine$double.eps, allow_null = TRUE)
  method
}

lc_method_from_row <- function(row) {
  if (is.null(row) || (is.data.frame(row) && !nrow(row))) return(NULL)
  if (is.data.frame(row)) row <- as.list(row[1L, , drop = FALSE])
  row
}

create_project <- function(parent_directory, name, description = NULL, project_code = NULL,
                           ion_modes = c("positive", "negative"), timezone = "Asia/Shanghai") {
  name <- validate_project_name(name)
  ion_modes <- validate_ion_modes(ion_modes)
  parent_directory <- normalize_project_path(parent_directory, must_work = TRUE)
  project_root <- file.path(parent_directory, project_slug(name))
  if (file.exists(project_root)) stop("The destination project directory already exists: ", project_root, call. = FALSE)

  create_project_directories(project_root)
  completed <- FALSE
  on.exit({
    if (!completed && dir.exists(project_root)) unlink(project_root, recursive = TRUE, force = TRUE)
  }, add = TRUE)

  created_at <- utc_now()
  project_id <- new_project_public_id()
  initialize_database(file.path(project_root, "project.sqlite"))
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)

  DBI::dbWithTransaction(conn, {
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO projects(id, project_id, project_code, name, description, timezone, created_at, updated_at)",
        "VALUES (1, ?, ?, ?, ?, ?, ?, ?)"
      ),
      params = list(project_id, db_text(project_code), name, db_text(description), timezone, created_at, created_at)
    )
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO method_configs(project_fk, version_number, status, created_at, updated_at)",
        "VALUES (1, 1, 'active', ?, ?)"
      ),
      params = list(created_at, created_at)
    )
    method_id <- DBI::dbGetQuery(conn, "SELECT id FROM method_configs WHERE project_fk = 1 AND status = 'active'")$id[[1L]]
    for (mode in ion_modes) {
      DBI::dbExecute(
        conn,
        "INSERT INTO acquisition_modes(method_config_fk, ion_mode, created_at) VALUES (?, ?, ?)",
        params = list(method_id, mode, created_at)
      )
      DBI::dbExecute(
        conn,
        paste(
          "INSERT INTO ms_methods(method_config_fk, ion_mode, created_at, updated_at)",
          "VALUES (?, ?, ?, ?)"
        ),
        params = list(method_id, mode, created_at, created_at)
      )
      DBI::dbExecute(
        conn,
        "UPDATE ms_methods SET adducts_json = ? WHERE method_config_fk = ? AND ion_mode = ?",
        params = list(
          as.character(jsonlite::toJSON(default_method_adducts(mode), auto_unbox = FALSE)),
          method_id, mode
        )
      )
      DBI::dbExecute(
        conn,
        paste(
          "INSERT INTO lc_methods(method_config_fk, ion_mode, created_at, updated_at)",
          "VALUES (?, ?, ?, ?)"
        ),
        params = list(method_id, mode, created_at, created_at)
      )
    }
    db_insert_audit(conn, "project_created", "project", project_id, list(name = name, ion_modes = ion_modes))
  })

  write_project_manifest(project_root, project_id, name, created_at)
  completed <- TRUE
  remember_recent_project(project_root)
  open_project(project_root)
}

open_project <- function(project_root) {
  project_root <- normalize_project_path(project_root, must_work = TRUE)
  manifest <- read_project_manifest(project_root)
  db_path <- file.path(project_root, manifest$database)
  if (!file.exists(db_path)) stop("Project database does not exist: ", db_path, call. = FALSE)
  initialize_database(db_path)

  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  project <- db_get_project(conn)
  if (!identical(as.character(project$project_id[[1L]]), as.character(manifest$project_id))) {
    stop("project.yml project ID does not match the database.", call. = FALSE)
  }
  remember_recent_project(project_root)
  project_snapshot(project_root)
}

project_snapshot <- function(project_root) {
  project_root <- normalize_project_path(project_root, must_work = TRUE)
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  project <- db_get_project(conn)
  method <- db_get_active_method(conn)
  list(
    root = project_root,
    manifest = read_project_manifest(project_root),
    project = project,
    method = method,
    ion_modes = db_get_acquisition_modes(conn, method$id[[1L]]),
    gradient = db_get_gradient(conn, method$id[[1L]]),
    gradients = db_get_gradients(conn, method$id[[1L]]),
    lc_methods = db_get_lc_methods(conn, method$id[[1L]]),
    ms_methods = db_get_ms_methods(conn, method$id[[1L]]),
    counts = db_project_counts(conn)
  )
}

update_project_metadata <- function(project_root, name, description = NULL, project_code = NULL) {
  name <- validate_project_name(name)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  project <- db_get_project(conn)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    DBI::dbExecute(
      conn,
      "UPDATE projects SET name = ?, description = ?, project_code = ?, updated_at = ? WHERE id = 1",
      params = list(name, db_text(description), db_text(project_code), now)
    )
    db_insert_audit(conn, "project_metadata_updated", "project", project$project_id[[1L]], list(name = name))
  })
  manifest <- read_project_manifest(project_root)
  write_project_manifest(project_root, manifest$project_id, name, manifest$created_at)
  project_snapshot(project_root)
}

assert_method_editable <- function(conn) {
  project <- db_get_project(conn)
  if (isTRUE(as.logical(project$method_locked[[1L]]))) {
    stop("This method already has committed compounds, so critical method fields are locked. Copy the project before changing them.", call. = FALSE)
  }
  invisible(TRUE)
}

save_method_configuration <- function(project_root, method, ion_modes, gradient = empty_gradient(),
                                      ms_methods = list(), lc_methods = list(), gradients = NULL) {
  ion_modes <- validate_ion_modes(ion_modes)
  method <- normalize_lc_method(method)
  method$lc_shared_across_ion_modes <- as.integer(isTRUE(as.logical(method$lc_shared_across_ion_modes)))
  gradient <- validate_gradient(gradient)
  per_mode_lc <- lapply(ion_modes, function(mode) {
    supplied <- lc_method_from_row(lc_methods[[mode]])
    normalize_lc_method(if (is.null(supplied)) method else supplied)
  })
  names(per_mode_lc) <- ion_modes
  per_mode_gradients <- lapply(ion_modes, function(mode) {
    supplied <- if (is.null(gradients)) NULL else gradients[[mode]]
    validate_gradient(if (is.null(supplied)) gradient else supplied)
  })
  names(per_mode_gradients) <- ion_modes
  mirrored <- per_mode_lc[[ion_modes[[1L]]]]
  mirrored$lc_shared_across_ion_modes <- method$lc_shared_across_ion_modes

  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  assert_method_editable(conn)
  active <- db_get_active_method(conn)
  method_id <- active$id[[1L]]
  now <- utc_now()

  DBI::dbWithTransaction(conn, {
    DBI::dbExecute(
      conn,
      paste(
        "UPDATE method_configs SET column_manufacturer = ?, column_name = ?, column_chemistry = ?,",
        "column_length_mm = ?, column_internal_diameter_mm = ?, particle_size_um = ?,",
        "column_temperature_c = ?, mobile_phase_a = ?, mobile_phase_b = ?, flow_rate_ml_min = ?,",
        "injection_volume_ul = ?, runtime_min = ?, notes = ?, lc_shared_across_ion_modes = ?, updated_at = ? WHERE id = ?"
      ),
      params = list(
        db_text(mirrored$column_manufacturer), db_text(mirrored$column_name), db_text(mirrored$column_chemistry),
        db_number(mirrored$column_length_mm), db_number(mirrored$column_internal_diameter_mm), db_number(mirrored$particle_size_um),
        db_number(mirrored$column_temperature_c), db_text(mirrored$mobile_phase_a), db_text(mirrored$mobile_phase_b),
        db_number(mirrored$flow_rate_ml_min), db_number(mirrored$injection_volume_ul), db_number(mirrored$runtime_min),
        db_text(mirrored$notes), mirrored$lc_shared_across_ion_modes, now, method_id
      )
    )

    DBI::dbExecute(conn, "DELETE FROM acquisition_modes WHERE method_config_fk = ?", params = list(method_id))
    for (mode in ion_modes) {
      DBI::dbExecute(
        conn,
        "INSERT INTO acquisition_modes(method_config_fk, ion_mode, created_at) VALUES (?, ?, ?)",
        params = list(method_id, mode, now)
      )
    }

    DBI::dbExecute(conn, "DELETE FROM lc_methods WHERE method_config_fk = ?", params = list(method_id))
    for (mode in ion_modes) {
      lc <- per_mode_lc[[mode]]
      DBI::dbExecute(
        conn,
        paste(
          "INSERT INTO lc_methods(method_config_fk, ion_mode, column_manufacturer, column_name, column_chemistry,",
          "column_length_mm, column_internal_diameter_mm, particle_size_um, column_temperature_c,",
          "mobile_phase_a, mobile_phase_b, flow_rate_ml_min, injection_volume_ul, runtime_min,",
          "notes, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
        ),
        params = list(
          method_id, mode, db_text(lc$column_manufacturer), db_text(lc$column_name), db_text(lc$column_chemistry),
          db_number(lc$column_length_mm), db_number(lc$column_internal_diameter_mm), db_number(lc$particle_size_um),
          db_number(lc$column_temperature_c), db_text(lc$mobile_phase_a), db_text(lc$mobile_phase_b),
          db_number(lc$flow_rate_ml_min), db_number(lc$injection_volume_ul), db_number(lc$runtime_min),
          db_text(lc$notes), now, now
        )
      )
    }

    DBI::dbExecute(conn, "DELETE FROM lc_gradient_steps WHERE method_config_fk = ?", params = list(method_id))
    for (mode in ion_modes) {
      mode_gradient <- per_mode_gradients[[mode]]
      if (!nrow(mode_gradient)) next
      for (i in seq_len(nrow(mode_gradient))) {
        DBI::dbExecute(
          conn,
          paste(
            "INSERT INTO lc_gradient_steps(method_config_fk, ion_mode, step_order, time_min, mobile_phase_a_percent,",
            "mobile_phase_b_percent, flow_rate_ml_min, created_at) VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
          ),
          params = list(
            method_id, mode, i, mode_gradient$time_min[[i]], mode_gradient$mobile_phase_a_percent[[i]],
            mode_gradient$mobile_phase_b_percent[[i]], mode_gradient$flow_rate_ml_min[[i]], now
          )
        )
      }
    }

    DBI::dbExecute(conn, "DELETE FROM ms_methods WHERE method_config_fk = ?", params = list(method_id))
    for (mode in ion_modes) {
      ms <- utils::modifyList(default_ms_method(mode), ms_methods[[mode]] %||% list(), keep.null = TRUE)
      adducts <- validate_method_adducts(mode, ms$adducts %||% method_adducts(ms))
      validate_ms_range(ms, "ms1")
      validate_ms_range(ms, "ms2")
      nonnegative_fields <- c("ms1_min_mz", "ms2_min_mz")
      positive_fields <- c("ms1_max_mz", "ms2_max_mz", "ms1_resolution", "ms2_resolution", "isolation_window_mz")
      for (field in nonnegative_fields) ms[[field]] <- safe_scalar_numeric(ms[[field]], field, min = 0, allow_null = TRUE)
      for (field in positive_fields) ms[[field]] <- safe_scalar_numeric(ms[[field]], field, min = .Machine$double.eps, allow_null = TRUE)
      DBI::dbExecute(
        conn,
        paste(
          "INSERT INTO ms_methods(method_config_fk, ion_mode, instrument_manufacturer, instrument_model, acquisition_type,",
          "ms1_min_mz, ms1_max_mz, ms2_min_mz, ms2_max_mz, ms1_resolution, ms2_resolution, collision_energy,",
          "isolation_window_mz, source_parameters_json, method_file_name, method_file_checksum, notes, adducts_json, created_at, updated_at)",
          "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
        ),
        params = list(
          method_id, mode, db_text(ms$instrument_manufacturer), db_text(ms$instrument_model),
          db_text(ms$acquisition_type), db_number(ms$ms1_min_mz), db_number(ms$ms1_max_mz), db_number(ms$ms2_min_mz), db_number(ms$ms2_max_mz),
          db_number(ms$ms1_resolution), db_number(ms$ms2_resolution), db_text(ms$collision_energy), db_number(ms$isolation_window_mz),
          db_text(ms$source_parameters_json), db_text(ms$method_file_name), db_text(ms$method_file_checksum),
          db_text(ms$notes), as.character(jsonlite::toJSON(adducts, auto_unbox = FALSE)), now, now
        )
      )
    }
    db_insert_audit(conn, "method_updated", "method_config", as.character(method_id), list(ion_modes = ion_modes))
  })
  project_snapshot(project_root)
}

create_staged_import_batch <- function(project_root, name = "Standards import") {
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    batch_id <- next_public_id(conn, "BATCH")
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO import_batches(batch_id, project_fk, batch_type, name, status, created_at, updated_at)",
        "VALUES (?, 1, 'standards', ?, 'staged', ?, ?)"
      ),
      params = list(batch_id, name, now, now)
    )
    batch_id
  })
}

commit_standard_record <- function(project_root, preferred_name,
                                   supplier = NULL, purity_value = NULL, purity_unit = "%",
                                   standard_storage_condition = NULL, solution_name = NULL,
                                   concentration_value = NULL, concentration_unit = NULL,
                                   solvent = NULL, preparation_date = NULL,
                                   solution_storage_condition = NULL, notes = NULL,
                                   import_batch_id = NULL, molecular_formula = NULL,
                                   cas_id = NULL, pubchem_cid = NULL, inchikey = NULL,
                                   canonical_smiles = NULL) {
  preferred_name <- trim_to_null(preferred_name)
  if (is.null(preferred_name)) stop("Compound name cannot be empty.", call. = FALSE)
  purity_value <- safe_scalar_numeric(purity_value, "Purity", min = 0, max = 100, allow_null = TRUE)
  concentration_value <- safe_scalar_numeric(concentration_value, "Concentration", min = 0, allow_null = TRUE)

  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    existing <- DBI::dbGetQuery(
      conn,
      "SELECT compound_id FROM compounds WHERE project_fk = 1 AND preferred_name = ? AND deleted_at IS NULL",
      params = list(preferred_name)
    )
    if (nrow(existing)) stop("A compound with this name already exists in the project; rename it.", call. = FALSE)
    batch_fk <- NA_integer_
    if (!is.null(trim_to_null(import_batch_id))) {
      batch <- DBI::dbGetQuery(
        conn,
        "SELECT id FROM import_batches WHERE batch_id = ? AND batch_type = 'standards' AND deleted_at IS NULL",
        params = list(import_batch_id)
      )
      if (nrow(batch) != 1L) stop("Cannot find the matching compound import batch.", call. = FALSE)
      batch_fk <- batch$id[[1L]]
    }
    compound_id <- next_public_id(conn, "COMPOUND")
    DBI::dbExecute(
      conn,
      paste(
        "INSERT INTO compounds(",
        "compound_id, project_fk, preferred_name, uploaded_name, molecular_formula, cas_id, pubchem_cid, inchikey,",
        "canonical_smiles, supplier, purity_value, purity_unit, standard_storage_condition,",
        "solution_name, concentration_value, concentration_unit, solvent, preparation_date,",
        "solution_storage_condition, notes, review_status, created_at, updated_at",
        ") VALUES (?, 1, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 'approved', ?, ?)"
      ),
      params = list(
        compound_id, preferred_name, preferred_name, db_text(molecular_formula), db_text(cas_id),
        db_text(pubchem_cid), db_text(inchikey), db_text(canonical_smiles),
        db_text(supplier), db_number(purity_value), db_text(purity_unit),
        db_text(standard_storage_condition), db_text(solution_name),
        db_number(concentration_value), db_text(concentration_unit), db_text(solvent),
        db_text(preparation_date), db_text(solution_storage_condition), db_text(notes),
        now, now
      )
    )
    list(compound_id = compound_id)
  })
}

list_project_compounds <- function(project_root) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT compound_id, preferred_name, uploaded_name, molecular_formula, supplier, cas_id, pubchem_cid,",
      "purity_value, purity_unit, concentration_value, concentration_unit, solvent,",
      "inchikey, canonical_smiles, hmdb_id, kegg_id, chebi_id, lipidmaps_id,",
      "standard_storage_condition, solution_name, preparation_date,",
      "solution_storage_condition, notes",
      "FROM compounds WHERE project_fk = 1 AND deleted_at IS NULL ORDER BY compound_id"
    )
  )
}

update_project_compound <- function(project_root, compound_id, fields) {
  allowed <- c(
    "preferred_name", "molecular_formula", "supplier", "cas_id", "pubchem_cid",
    "inchikey", "canonical_smiles", "hmdb_id", "kegg_id", "chebi_id", "lipidmaps_id",
    "purity_value", "purity_unit", "standard_storage_condition", "solution_name",
    "concentration_value", "concentration_unit", "solvent", "preparation_date",
    "solution_storage_condition", "notes"
  )
  if (is.null(names(fields)) || !length(fields) || any(!names(fields) %in% allowed)) {
    stop("Contains fields that cannot be edited.", call. = FALSE)
  }
  conn <- db_connect_project(project_root)
  finished <- FALSE
  on.exit(if (!finished) DBI::dbDisconnect(conn), add = TRUE)
  now <- utc_now()
  DBI::dbWithTransaction(conn, {
    if ("preferred_name" %in% names(fields)) {
      name <- trim_to_null(fields$preferred_name)
      if (is.null(name)) stop("Compound name cannot be empty.", call. = FALSE)
      clash <- DBI::dbGetQuery(
        conn,
        "SELECT compound_id FROM compounds WHERE project_fk = 1 AND preferred_name = ? AND compound_id <> ? AND deleted_at IS NULL",
        params = list(name, compound_id)
      )
      if (nrow(clash)) stop("A compound with this name already exists in the project; rename it.", call. = FALSE)
      fields$preferred_name <- name
    }
    exists <- DBI::dbGetQuery(
      conn,
      "SELECT compound_id FROM compounds WHERE compound_id = ? AND project_fk = 1 AND deleted_at IS NULL",
      params = list(compound_id)
    )
    if (nrow(exists) != 1L) stop("The compound to update no longer exists.", call. = FALSE)
    assignments <- paste0(names(fields), " = ?")
    values <- lapply(names(fields), function(field) {
      if (identical(field, "purity_value")) {
        db_number(safe_scalar_numeric(fields[[field]], "Purity", min = 0, max = 100, allow_null = TRUE))
      } else if (identical(field, "concentration_value")) {
        db_number(safe_scalar_numeric(fields[[field]], "Concentration", min = 0, allow_null = TRUE))
      } else {
        db_text(fields[[field]])
      }
    })
    DBI::dbExecute(
      conn,
      paste0(
        "UPDATE compounds SET ", paste(c(assignments, "updated_at = ?"), collapse = ", "),
        " WHERE compound_id = ? AND project_fk = 1 AND deleted_at IS NULL"
      ),
      params = c(values, list(now, compound_id))
    )
  })
  DBI::dbDisconnect(conn)
  finished <- TRUE
  invisible(list_project_compounds(project_root))
}
