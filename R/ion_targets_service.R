ion_target_rule_version <- function() "common-adducts-v1"

ion_target_adduct_catalog <- function(ion_mode) {
  ion_mode <- match.arg(ion_mode, c("positive", "negative"))
  names <- if (ion_mode == "positive") {
    c("[M+H]+", "[M+Na]+", "[M+NH4]+", "[M+K]+", "[M+Li]+", "[M]+", "[M+H-H2O]+", "[M+H2O+H]+", "[M+2Na-H]+")
  } else {
    c("[M-H]-", "[M+Cl]-", "[M+CHO2]-", "[M+C2H3O2]-", "[M+Na-2H]-", "[M+K-2H]-", "[M+Br]-", "[M]-")
  }
  catalog <- MetaboCoreUtils::adducts(polarity = ion_mode)[names, , drop = FALSE]
  catalog$label <- if (ion_mode == "negative") {
    c(
      "[M-H]-", "[M+Cl]-", "[M+CHO2]- (formate)", "[M+C2H3O2]- (acetate)",
      "[M+Na-2H]-", "[M+K-2H]-", "[M+Br]-", "[M]-"
    )
  } else names
  catalog$default <- names == if (ion_mode == "positive") "[M+H]+" else "[M-H]-"
  catalog
}

rmassbank_adduct_annotation_note <- function() {
  paste0(
    "RMassBank automatic fragment-formula annotation currently supports: positive [M+H]+, [M+Na]+, [M+NH4]+, [M+K]+, [M]+;",
    "Negative [M-H]-, [M+Cl]-, [M+CHO2]- (RMassBank writes [M+HCOOH-H]-), [M+C2H3O2]- ([M+CH3COO]-), [M]-.",
    "Unlisted adducts can still generate Ion Targets and match peaks, but EIC Review will not assign fragment formulas."
  )
}

assert_ion_mode_enabled <- function(conn, method_config_fk, ion_mode) {
  ion_mode <- match.arg(ion_mode, c("positive", "negative"))
  enabled <- db_get_acquisition_modes(conn, method_config_fk)
  if (!ion_mode %in% enabled) stop("This Project does not enable that ion mode.", call. = FALSE)
  ion_mode
}

ion_formula_elements <- function(formula) {
  tokens <- regmatches(formula, gregexpr("[A-Z][a-z]?[0-9]*", formula, perl = TRUE))[[1L]]
  if (!length(tokens) || identical(tokens, character(0))) stop("Formula cannot be parsed.", call. = FALSE)
  symbols <- sub("[0-9]+$", "", tokens)
  counts <- sub("^[A-Za-z]+", "", tokens)
  counts[counts == ""] <- "1"
  values <- stats::setNames(as.numeric(counts), symbols)
  tapply(values, names(values), sum)
}

format_ion_formula <- function(elements, charge) {
  elements <- elements[elements > 0]
  if (!length(elements)) return(NA_character_)
  preferred <- c(intersect("C", names(elements)), intersect("H", names(elements)), sort(setdiff(names(elements), c("C", "H"))))
  body <- paste0(preferred, ifelse(elements[preferred] == 1, "", elements[preferred]), collapse = "")
  sign <- if (charge > 0) "+" else "-"
  charge_text <- if (abs(charge) == 1) sign else paste0(abs(charge), sign)
  paste0("[", body, "]", charge_text)
}

calculate_ion_formula <- function(neutral_formula, rule) {
  elements <- ion_formula_elements(neutral_formula) * as.numeric(rule$mass_multi[[1L]])
  add <- ion_formula_elements(as.character(rule$formula_add[[1L]]))
  subtract <- ion_formula_elements(as.character(rule$formula_sub[[1L]]))
  for (symbol in names(add)) {
    current <- elements[symbol]
    if (is.na(current)) current <- 0
    elements[symbol] <- current + add[[symbol]]
  }
  for (symbol in names(subtract)) {
    current <- elements[symbol]
    if (is.na(current)) current <- 0
    elements[symbol] <- current - subtract[[symbol]]
  }
  if (any(elements < 0)) return(NA_character_)
  format_ion_formula(elements, as.integer(rule$charge[[1L]]))
}

normalize_rt_values <- function(rt_values, compound_ids) {
  if (is.null(rt_values)) return(stats::setNames(as.list(rep(NA_real_, length(compound_ids))), compound_ids))
  if (is.data.frame(rt_values)) {
    if (!all(c("compound_id", "reference_rt_min") %in% names(rt_values))) {
      stop("RT data must include compound_id and reference_rt_min.", call. = FALSE)
    }
    rt_values <- stats::setNames(as.list(rt_values$reference_rt_min), rt_values$compound_id)
  }
  if (is.atomic(rt_values)) rt_values <- as.list(rt_values)
  result <- stats::setNames(as.list(rep(NA_real_, length(compound_ids))), compound_ids)
  for (compound_id in intersect(names(rt_values), compound_ids)) {
    raw <- rt_values[[compound_id]]
    if (is.null(raw) || !length(raw) || is.na(raw[[1L]]) || !nzchar(trimws(as.character(raw[[1L]])))) next
    value <- suppressWarnings(as.numeric(raw[[1L]]))
    if (is.na(value)) value <- Inf
    result[[compound_id]] <- value
  }
  result
}

ion_target_workspace <- function(project_root, ion_mode) {
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  method <- db_get_active_method(conn)
  ion_mode <- assert_ion_mode_enabled(conn, method$id[[1L]], ion_mode)
  compounds <- db_get_ion_target_compounds(conn, method$id[[1L]], ion_mode)
  if (nrow(compounds)) {
    calculated_mass <- rep(NA_real_, nrow(compounds))
    eligibility <- rep("Ready", nrow(compounds))
    for (i in seq_len(nrow(compounds))) {
      formula <- trim_to_null(compounds$molecular_formula[[i]])
      stored_mass <- compounds$monoisotopic_mass[[i]]
      if (is.null(formula)) {
        if (is.finite(stored_mass) && stored_mass > 0) {
          calculated_mass[[i]] <- stored_mass
        } else {
          eligibility[[i]] <- "Missing formula"
        }
        next
      }
      calculated <- tryCatch({
        standardized <- MetaboCoreUtils::standardizeFormula(formula)
        as.numeric(MetaboCoreUtils::calculateMass(standardized))
      }, error = function(e) NA_real_, warning = function(w) NA_real_)
      calculated_mass[[i]] <- calculated
      if (!is.finite(calculated)) {
        eligibility[[i]] <- "Formula parse error"
      } else if (is.finite(compounds$monoisotopic_mass[[i]])) {
        ppm <- abs(compounds$monoisotopic_mass[[i]] - calculated) / calculated * 1e6
        if (ppm > 5 && abs(compounds$monoisotopic_mass[[i]] - calculated) > 0.001) eligibility[[i]] <- "Formula/mass conflict"
      }
    }
    compounds$calculated_neutral_mass <- calculated_mass
    compounds$eligibility <- eligibility
  }
  list(
    method = method,
    ms_method = db_get_ms_methods(conn, method$id[[1L]])[[ion_mode]],
    compounds = compounds,
    targets = db_get_ion_targets_for_method(conn, method$id[[1L]], ion_mode),
    ion_mode = ion_mode
  )
}

preview_ion_targets <- function(project_root, ion_mode, compound_ids, adducts,
                                rt_values = NULL, collision_ppm = 5) {
  workspace <- ion_target_workspace(project_root, ion_mode)
  compounds <- workspace$compounds
  compound_ids <- unique(as.character(compound_ids))
  adducts <- unique(as.character(adducts))
  if (!length(compound_ids)) stop("Select at least one Compound.", call. = FALSE)
  catalog <- ion_target_adduct_catalog(ion_mode)
  if (!length(adducts)) stop("Select at least one adduct.", call. = FALSE)
  if (any(!adducts %in% rownames(catalog))) stop("Contains adducts not supported in the current ion mode.", call. = FALSE)
  if (any(!compound_ids %in% compounds$compound_id)) stop("The selection includes unavailable or unreviewed Compounds.", call. = FALSE)
  compounds <- compounds[match(compound_ids, compounds$compound_id), , drop = FALSE]
  rt_values <- normalize_rt_values(rt_values, compound_ids)
  runtime <- db_number(workspace$method$runtime_min)
  existing_all <- workspace$targets
  historical <- local({
    conn <- db_connect_project(project_root, read_only = TRUE)
    on.exit(DBI::dbDisconnect(conn), add = TRUE)
    db_get_ion_targets_for_method(conn, workspace$method$id[[1L]], ion_mode, include_deleted = TRUE)
  })
  version <- as.character(utils::packageVersion("MetaboCoreUtils"))
  rows <- vector("list", length(compound_ids) * length(adducts))
  index <- 0L
  for (i in seq_len(nrow(compounds))) {
    compound <- compounds[i, , drop = FALSE]
    rt <- rt_values[[compound$compound_id[[1L]]]]
    rt_error <- if (!is.na(rt) && (!is.finite(rt) || rt < 0)) {
      "RT must be a number ≥ 0"
    } else if (!is.na(rt) && !is.na(runtime) && rt > runtime) {
      paste0("RT exceeds method runtime ", runtime, " min")
    } else NULL
    for (adduct in adducts) {
      index <- index + 1L
      rule <- catalog[adduct, , drop = FALSE]
      messages <- character()
      status <- "new_target"
      formula <- trim_to_null(compound$molecular_formula[[1L]])
      neutral_mass <- compound$calculated_neutral_mass[[1L]]
      mz <- NA_real_
      ion_formula <- NA_character_
      if (is.null(formula)) {
        if (is.finite(neutral_mass) && neutral_mass > 0) {
          mz <- tryCatch(as.numeric(MetaboCoreUtils::mass2mz(neutral_mass, adduct)), error = function(e) NA_real_)
          if (!is.finite(mz) || mz <= 0) {
            status <- "error"
            messages <- c(messages, "Theoretical m/z calculation failed")
          }
        } else {
          status <- "error"
          messages <- c(messages, "Missing formula, cannot auto-generate")
        }
      } else if (!is.finite(neutral_mass)) {
        status <- "error"
        messages <- c(messages, "Formula cannot be parsed")
      } else {
        formula <- as.character(MetaboCoreUtils::standardizeFormula(formula))
        mz <- tryCatch(as.numeric(MetaboCoreUtils::formula2mz(formula, adduct)), error = function(e) NA_real_)
        ion_formula <- tryCatch(calculate_ion_formula(formula, rule), error = function(e) NA_character_)
        if (!is.finite(mz) || mz <= 0) {
          status <- "error"
          messages <- c(messages, "Theoretical m/z calculation failed")
        }
      }
      if (!is.null(rt_error)) {
        status <- "error"
        messages <- c(messages, rt_error)
      }
      if (identical(compound$eligibility[[1L]], "Formula/mass conflict")) {
        messages <- c(messages, "Stored mass does not match the formula-calculated mass; using the formula-calculated value")
      }
      same <- existing_all$compound_id == compound$compound_id[[1L]] & existing_all$adduct == adduct &
        existing_all$charge == as.integer(rule$charge[[1L]]) & existing_all$multimer == 1L
      if (status != "error" && any(same)) {
        status <- "already_exists"
        messages <- c(messages, "The same Ion Target already exists and will be skipped")
      }
      deleted_same <- historical$compound_id == compound$compound_id[[1L]] & historical$adduct == adduct &
        historical$charge == as.integer(rule$charge[[1L]]) & historical$multimer == 1L & !is.na(historical$deleted_at)
      if (status != "already_exists" && any(deleted_same)) {
        status <- "error"
        messages <- c(messages, "A deleted target already exists in the same dimension; restore it explicitly instead of silently recreating it")
      }
      ms <- workspace$ms_method
      if (status != "error" && nrow(ms) && is.finite(mz)) {
        min_mz <- db_number(ms$ms1_min_mz)
        max_mz <- db_number(ms$ms1_max_mz)
        if ((!is.na(min_mz) && mz < min_mz) || (!is.na(max_mz) && mz > max_mz)) {
          messages <- c(messages, "Theoretical m/z is outside the current MS1 range")
        }
      }
      rows[[index]] <- data.frame(
        compound_fk = compound$id[[1L]], compound_id = compound$compound_id[[1L]],
        preferred_name = compound$preferred_name[[1L]],
        uploaded_name = compound$uploaded_name[[1L]],
        ion_mode = ion_mode, adduct = adduct,
        charge = as.integer(rule$charge[[1L]]), multimer = 1L,
        neutral_formula = formula %||% NA_character_, ion_formula = ion_formula,
        neutral_monoisotopic_mass = neutral_mass, mass_shift = as.numeric(rule$mass_add[[1L]]),
        theoretical_mz = mz, reference_rt_min = rt, status = status,
        message = paste(unique(messages), collapse = "; "), calculation_engine = "MetaboCoreUtils",
        calculation_version = version, rule_version = ion_target_rule_version(), stringsAsFactors = FALSE
      )
    }
  }
  result <- do.call(rbind, rows)
  comparable <- result$status != "error" & is.finite(result$theoretical_mz)
  reference <- rbind(
    data.frame(compound_id = result$compound_id[comparable], theoretical_mz = result$theoretical_mz[comparable], stringsAsFactors = FALSE),
    data.frame(compound_id = existing_all$compound_id, theoretical_mz = existing_all$theoretical_mz, stringsAsFactors = FALSE)
  )
  if (nrow(reference) > 1L) {
    for (i in which(comparable)) {
      ppm <- abs(reference$theoretical_mz - result$theoretical_mz[[i]]) / result$theoretical_mz[[i]] * 1e6
      collision <- reference$compound_id != result$compound_id[[i]] & ppm <= collision_ppm
      if (any(collision, na.rm = TRUE)) {
        collision_message <- paste0("Within ", collision_ppm, " ppm of another Compound's target")
        result$message[[i]] <- paste(c(result$message[[i]], collision_message)[nzchar(c(result$message[[i]], collision_message))], collapse = "; ")
      }
    }
  }
  result
}

save_ion_targets <- function(project_root, ion_mode, compound_ids, adducts,
                             rt_values = NULL, collision_ppm = 5, actor = "user") {
  preview <- preview_ion_targets(project_root, ion_mode, compound_ids, adducts, rt_values, collision_ppm)
  if (any(preview$status == "error")) stop("Blocking issues present; fix them before saving.", call. = FALSE)
  conn <- db_connect_project(project_root)
  on.exit(DBI::dbDisconnect(conn), add = TRUE)
  method <- db_get_active_method(conn)
  assert_ion_mode_enabled(conn, method$id[[1L]], ion_mode)
  now <- utc_now()
  transaction_open <- TRUE
  on.exit(if (transaction_open) DBI::dbRollback(conn), add = TRUE)
  DBI::dbBegin(conn)
  rt_actions <- c(created = 0L, updated = 0L, unchanged = 0L)
  rt_values <- normalize_rt_values(rt_values, unique(preview$compound_id))
  compounds <- unique(preview[, c("compound_fk", "compound_id"), drop = FALSE])
  for (i in seq_len(nrow(compounds))) {
    rt <- rt_values[[compounds$compound_id[[i]]]]
    if (is.na(rt)) next
    outcome <- db_upsert_reference_rt(conn, compounds$compound_fk[[i]], method$id[[1L]], ion_mode, rt, now)
    rt_actions[[outcome$action]] <- rt_actions[[outcome$action]] + 1L
    if (outcome$action != "unchanged") {
      db_insert_audit(conn, paste0("reference_rt_", outcome$action), "reference_retention_time",
                      outcome$reference_rt_id, list(compound_id = compounds$compound_id[[i]], ion_mode = ion_mode, reference_rt_min = rt), actor)
    }
  }
  inserted <- character()
  new_rows <- preview[preview$status == "new_target", , drop = FALSE]
  if (nrow(new_rows)) {
    for (i in seq_len(nrow(new_rows))) inserted <- c(inserted, db_insert_ion_target(conn, as.list(new_rows[i, ]), method$id[[1L]], now))
  }
  db_insert_audit(
    conn, "ion_targets_generated", "method_config", as.character(method$id[[1L]]),
    list(ion_mode = ion_mode, selected_compounds = unique(preview$compound_id), adducts = unique(preview$adduct),
         inserted_target_ids = inserted, skipped_existing = sum(preview$status == "already_exists"), rule_version = ion_target_rule_version()),
    actor
  )
  DBI::dbCommit(conn)
  transaction_open <- FALSE
  saved_preview <- preview
  saved_preview$status[saved_preview$status == "new_target"] <- "created"
  list(
    preview = saved_preview, inserted_target_ids = inserted, inserted = length(inserted),
    skipped_existing = sum(preview$status == "already_exists"), rt_actions = as.list(rt_actions),
    project = project_snapshot(project_root)
  )
}

ensure_mapped_ion_targets <- function(project_root, raw_file_id, actor = "system") {
  empty <- data.frame(compound_id = character(), adduct = character(), stringsAsFactors = FALSE)
  conn <- db_connect_project(project_root, read_only = TRUE)
  on.exit({
    if (!is.null(conn) && DBI::dbIsValid(conn)) DBI::dbDisconnect(conn)
  }, add = TRUE)
  file <- DBI::dbGetQuery(
    conn,
    "SELECT id, ion_mode FROM raw_files WHERE raw_file_id = ? AND deleted_at IS NULL",
    params = list(raw_file_id)
  )
  if (!nrow(file)) stop("Cannot find the raw file.", call. = FALSE)
  mapped <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT c.compound_id FROM raw_file_compound_mappings m",
      "JOIN compounds c ON c.id = m.compound_fk",
      "WHERE m.raw_file_fk = ? AND m.deleted_at IS NULL AND c.deleted_at IS NULL"
    ),
    params = list(file$id[[1L]])
  )$compound_id
  if (!length(mapped)) return(empty)
  ion_mode <- file$ion_mode[[1L]]
  ms <- db_get_ms_methods(conn, db_get_active_method(conn)$id[[1L]])[[ion_mode]]
  adducts <- validate_method_adducts(ion_mode, method_adducts(ms))
  DBI::dbDisconnect(conn)
  conn <- NULL

  preview <- preview_ion_targets(project_root, ion_mode, mapped, adducts, rt_values = NULL)
  keepers <- setdiff(unique(preview$compound_id), unique(preview$compound_id[preview$status == "error"]))
  if (!length(keepers)) return(empty)
  save_ion_targets(project_root, ion_mode, keepers, adducts, rt_values = NULL, actor = actor)$preview
}
