review_compound_fields <- function() {
  c(
    "preferred_name", "synonym", "cas_id", "pubchem_cid", "inchikey", "canonical_smiles",
    "isomeric_smiles", "inchi", "molecular_formula", "monoisotopic_mass", "molecular_weight",
    "hmdb_id", "kegg_id", "chebi_id", "lipidmaps_id", "kingdom", "superclass", "class",
    "subclass", "direct_parent"
  )
}

review_input_field_map <- function() {
  c(
    preferred_name = "name", synonym = "synonym", cas_id = "cas_id", pubchem_cid = "pubchem_cid",
    inchikey = "inchikey", canonical_smiles = "smiles", molecular_formula = "molecular_formula",
    monoisotopic_mass = "exact_mass",
    hmdb_id = "hmdb_id", kegg_id = "kegg_id", chebi_id = "chebi_id",
    lipidmaps_id = "lipidmaps_id", class = "class"
  )
}

review_value <- function(x) {
  value <- trim_to_null(x)
  if (is.null(value)) NA_character_ else value
}

normalized_review_text <- function(x) {
  value <- review_value(x)
  if (is.na(value)) return(NA_character_)
  tolower(gsub("[^[:alnum:]]+", "", iconv(value, to = "ASCII//TRANSLIT", sub = ""), perl = TRUE))
}

normalized_review_structure <- function(x) {
  value <- review_value(x)
  if (is.na(value)) return(NA_character_)
  gsub("[[:space:]]+", "", value, perl = TRUE)
}

inchikey_connectivity <- function(x) {
  value <- toupper(review_value(x))
  if (is.na(value) || !grepl("^[A-Z]{14}-", value)) return(NA_character_)
  substr(value, 1L, 14L)
}

selected_candidate_as_list <- function(conn, import_row_fk) {
  row <- DBI::dbGetQuery(
    conn,
    paste(
      "SELECT cc.* FROM standard_import_rows sir",
      "JOIN compound_candidates cc ON cc.id = sir.selected_candidate_fk",
      "WHERE sir.id = ?"
    ),
    params = list(import_row_fk)
  )
  if (!nrow(row)) NULL else as.list(row[1L, , drop = FALSE])
}

review_final_values_as_list <- function(conn, import_row_fk) {
  values <- db_get_review_field_values(conn, import_row_fk)
  if (!nrow(values)) return(list())
  stats::setNames(as.list(values$final_value), values$field_name)
}

review_identity_values <- function(conn, row) {
  candidate <- selected_candidate_as_list(conn, row$id[[1L]]) %||% list()
  reviewed <- review_final_values_as_list(conn, row$id[[1L]])
  input_map <- review_input_field_map()
  values <- list()
  for (field in review_compound_fields()) {
    reviewed_value <- trim_to_null(reviewed[[field]])
    candidate_value <- trim_to_null(candidate[[field]])
    input_field <- unname(input_map[field])
    input_value <- if (length(input_field) && input_field %in% names(row)) trim_to_null(row[[input_field]][[1L]]) else NULL
    values[[field]] <- reviewed_value %||% candidate_value %||% input_value %||% NA_character_
  }
  values
}

compound_duplicate_rules <- function(identity, compound) {
  matches <- list()
  add <- function(type, score, evidence) matches[[length(matches) + 1L]] <<- list(type = type, score = score, evidence = evidence)
  input_inchikey <- toupper(review_value(identity$inchikey))
  existing_inchikey <- toupper(review_value(compound$inchikey))
  if (!is.na(input_inchikey) && !is.na(existing_inchikey) && identical(input_inchikey, existing_inchikey)) {
    add("exact_structure", 1.00, list(field = "inchikey", value = input_inchikey))
  } else {
    input_connectivity <- inchikey_connectivity(input_inchikey)
    existing_connectivity <- inchikey_connectivity(existing_inchikey)
    if (!is.na(input_connectivity) && identical(input_connectivity, existing_connectivity)) {
      add("same_connectivity", 0.95, list(field = "inchikey_connectivity", value = input_connectivity))
    }
  }
  input_cid <- review_value(identity$pubchem_cid)
  existing_cid <- review_value(compound$pubchem_cid)
  if (!is.na(input_cid) && identical(input_cid, existing_cid)) add("same_pubchem", 0.98, list(field = "pubchem_cid", value = input_cid))
  input_smiles <- normalized_review_structure(identity$canonical_smiles)
  existing_smiles <- normalized_review_structure(compound$canonical_smiles)
  if (!is.na(input_smiles) && identical(input_smiles, existing_smiles)) add("same_normalized_structure", 0.97, list(field = "canonical_smiles", value = input_smiles))
  input_cas <- review_value(identity$cas_id)
  existing_cas <- review_value(compound$cas_id)
  if (!is.na(input_cas) && identical(input_cas, existing_cas)) add("same_cas", 0.85, list(field = "cas_id", value = input_cas))
  input_name <- normalized_review_text(identity$preferred_name)
  existing_name <- normalized_review_text(compound$preferred_name)
  if (!is.na(input_name) && identical(input_name, existing_name)) add("same_normalized_name", 0.60, list(field = "preferred_name", value = input_name))
  matches
}

run_standard_duplicate_check_conn <- function(conn, row, now = utc_now(), preserve_decisions = TRUE) {
  import_row_fk <- row$id[[1L]]
  decision_snapshot <- if (isTRUE(preserve_decisions)) {
    db_get_duplicate_decision_snapshot(conn, import_row_fk)
  } else {
    data.frame()
  }
  db_clear_duplicate_matches(conn, import_row_fk)
  identity <- review_identity_values(conn, row)
  compounds <- DBI::dbGetQuery(conn, "SELECT * FROM compounds WHERE project_fk = 1 AND deleted_at IS NULL ORDER BY id")
  if (nrow(compounds)) {
    for (i in seq_len(nrow(compounds))) {
      compound <- compounds[i, , drop = FALSE]
      rules <- compound_duplicate_rules(identity, compound)
      if (!length(rules)) next
      for (rule in rules) {
        db_upsert_duplicate_match(
          conn, import_row_fk, "compound", compound$compound_id[[1L]], rule$type, rule$score,
          jsonlite::toJSON(rule$evidence, auto_unbox = TRUE, null = "null", na = "null"), now
        )
      }
    }
  }
  if (isTRUE(preserve_decisions)) {
    db_restore_duplicate_decisions(conn, import_row_fk, decision_snapshot, now)
    db_refresh_duplicate_target_state(conn, import_row_fk, now)
    strong_duplicate <- DBI::dbGetQuery(
      conn,
      paste(
        "SELECT COUNT(*) AS n FROM duplicate_matches WHERE import_row_fk = ?",
        "AND matched_entity_type = 'compound'",
        "AND match_type IN ('existing_id', 'exact_structure', 'same_pubchem', 'same_normalized_structure')"
      ),
      params = list(import_row_fk)
    )$n[[1L]] > 0L
    if (identical(row$final_action[[1L]], "add_new") && strong_duplicate) {
      db_reset_row_review_decision(conn, import_row_fk, now)
    }
  } else {
    db_reset_row_review_decision(conn, import_row_fk, now)
  }
  db_get_duplicate_matches(conn, import_row_fk)
}

best_duplicate_compound_id <- function(matches) {
  compound <- matches[matches$matched_entity_type == "compound", , drop = FALSE]
  if (!nrow(compound)) return(NULL)
  compound$matched_entity_public_id[[which.max(compound$score)]]
}

duplicate_match_label <- function(match_type) {
  labels <- c(
    existing_id = "Existing ID", exact_structure = "Full InChIKey", same_connectivity = "Same connectivity",
    same_pubchem = "Same PubChem CID", same_normalized_structure = "Same normalized structure",
    same_cas = "Same CAS", same_normalized_name = "Same normalized name",
    same_standard_identity = "Same Compound + supplier/catalog/lot"
  )
  unname(labels[match_type] %||% match_type)
}
