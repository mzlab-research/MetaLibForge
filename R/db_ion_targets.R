db_get_ion_target_compounds <- function(conn, method_config_fk, ion_mode) {
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT c.id, c.compound_id, c.preferred_name, c.uploaded_name, c.molecular_formula, c.monoisotopic_mass,",
      "rr.reference_rt_id, rr.reference_rt_min, rr.source_type AS rt_source,",
      "COUNT(DISTINCT CASE WHEN it.deleted_at IS NULL THEN it.id END) AS existing_target_count",
      "FROM compounds c",
      "LEFT JOIN reference_retention_times rr",
      "ON rr.compound_fk = c.id AND rr.method_config_fk = ? AND rr.ion_mode = ? AND rr.deleted_at IS NULL",
      "LEFT JOIN ion_targets it",
      "ON it.compound_fk = c.id AND it.method_config_fk = ? AND it.ion_mode = ?",
      "WHERE c.project_fk = 1 AND c.deleted_at IS NULL AND c.review_status = 'approved'",
      "GROUP BY c.id, c.compound_id, c.preferred_name, c.uploaded_name, c.molecular_formula, c.monoisotopic_mass,",
      "rr.reference_rt_id, rr.reference_rt_min, rr.source_type",
      "ORDER BY c.preferred_name COLLATE NOCASE, c.compound_id"
    ),
    params = list(method_config_fk, ion_mode, method_config_fk, ion_mode)
  )
}

db_get_ion_targets_for_method <- function(conn, method_config_fk, ion_mode, include_deleted = FALSE) {
  deleted_clause <- if (isTRUE(include_deleted)) "" else "AND it.deleted_at IS NULL"
  DBI::dbGetQuery(
    conn,
    paste(
      "SELECT it.*, c.compound_id, c.preferred_name, c.uploaded_name FROM ion_targets it",
      "JOIN compounds c ON c.id = it.compound_fk",
      "WHERE it.method_config_fk = ? AND it.ion_mode = ?", deleted_clause,
      "ORDER BY it.theoretical_mz, c.compound_id, it.adduct"
    ),
    params = list(method_config_fk, ion_mode)
  )
}

db_upsert_reference_rt <- function(conn, compound_fk, method_config_fk, ion_mode,
                                   reference_rt_min, now = utc_now(), source_type = "manual") {
  source_type <- match.arg(source_type, c("input", "measured", "imported", "manual"))
  existing <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT id, reference_rt_id, reference_rt_min FROM reference_retention_times",
      "WHERE compound_fk = ? AND method_config_fk = ? AND ion_mode = ? AND deleted_at IS NULL"
    ),
    params = list(compound_fk, method_config_fk, ion_mode)
  )
  if (nrow(existing)) {
    changed <- !isTRUE(all.equal(existing$reference_rt_min[[1L]], reference_rt_min, tolerance = 1e-10))
    if (changed) {
      DBI::dbExecute(
        conn,
        paste(
          "UPDATE reference_retention_times SET reference_rt_min = ?, source_type = ?,",
          "review_status = 'approved', updated_at = ? WHERE id = ?"
        ),
        params = list(reference_rt_min, source_type, now, existing$id[[1L]])
      )
    }
    return(list(reference_rt_id = existing$reference_rt_id[[1L]], action = if (changed) "updated" else "unchanged"))
  }

  reference_rt_id <- next_public_id(conn, "REFERENCE_RT")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO reference_retention_times(",
      "reference_rt_id, compound_fk, method_config_fk, ion_mode, reference_rt_min, source_type,",
      "review_status, created_at, updated_at) VALUES (?, ?, ?, ?, ?, ?, 'approved', ?, ?)"
    ),
    params = list(reference_rt_id, compound_fk, method_config_fk, ion_mode, reference_rt_min, source_type, now, now)
  )
  list(reference_rt_id = reference_rt_id, action = "created")
}

db_insert_ion_target <- function(conn, target, method_config_fk, now = utc_now()) {
  ion_target_id <- next_public_id(conn, "ION_TARGET")
  DBI::dbExecute(
    conn,
    paste(
      "INSERT INTO ion_targets(",
      "ion_target_id, compound_fk, method_config_fk, ion_mode, adduct, charge, multimer,",
      "neutral_formula, ion_formula, neutral_monoisotopic_mass, mass_shift, theoretical_mz,",
      "calculation_engine, calculation_version, rule_version, status, created_at, updated_at)",
      "VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 'active', ?, ?)"
    ),
    params = list(
      ion_target_id, target$compound_fk, method_config_fk, target$ion_mode, target$adduct,
      target$charge, target$multimer, trim_to_null(target$neutral_formula) %||% "", db_text(target$ion_formula),
      target$neutral_monoisotopic_mass, target$mass_shift, target$theoretical_mz,
      target$calculation_engine, target$calculation_version, target$rule_version, now, now
    )
  )
  ion_target_id
}
