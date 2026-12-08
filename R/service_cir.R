cir_base_url <- function() {
  sub("/+$", "", getOption("mlb.cir_base_url", "https://cactus.nci.nih.gov/chemical/structure"))
}

valid_cir_value <- function(value) {
  value <- trimws(as.character(value %||% ""))
  nzchar(value) && !grepl("<html|<!doctype|Chemical Identifier Resolver|Page not found", value, ignore.case = TRUE)
}

cir_lookup <- function(project_root, conn, query_type, query_value, representation,
                       refresh = FALSE, transport = NULL) {
  url <- paste0(
    cir_base_url(), "/", api_path_component(query_value), "/", representation
  )
  response <- cached_api_get(
    project_root, conn, "cir", paste0(representation, "_", query_type), query_value, url,
    refresh = refresh, transport = transport
  )
  value <- if (response$status_code >= 200L && response$status_code < 300L) trimws(api_response_text(response)) else ""
  if (!valid_cir_value(value)) value <- NA_character_
  list(value = value, response = response)
}

cir_resolve <- function(project_root, conn, query_type, query_value, refresh = FALSE, transport = NULL) {
  inchi <- cir_lookup(project_root, conn, query_type, query_value, "stdinchi", refresh, transport)
  inchikey <- cir_lookup(project_root, conn, query_type, query_value, "stdinchikey", refresh, transport)
  smiles <- cir_lookup(project_root, conn, query_type, query_value, "smiles", refresh, transport)
  inchikey_value <- normalize_inchikey(inchikey$value)
  found <- any(!is.na(c(inchi$value, inchikey_value, smiles$value)))
  list(
    found = found,
    query_type = query_type,
    query_value = query_value,
    inchi = inchi$value,
    inchikey = inchikey_value,
    smiles = smiles$value,
    cache_entry_id = inchikey$response$cache_entry_id %||% inchi$response$cache_entry_id %||% smiles$response$cache_entry_id,
    responses = list(inchi = inchi$response, inchikey = inchikey$response, smiles = smiles$response)
  )
}

cir_candidate <- function(result, preferred_name) {
  list(
    provider = "cir",
    source_identifier = normalize_inchikey(result$inchikey) %||% result$query_value,
    preferred_name = preferred_name,
    synonym = NA_character_, synonyms_json = "[]", cas_id = NA_character_, pubchem_cid = NA_character_,
    inchikey = normalize_inchikey(result$inchikey), canonical_smiles = result$smiles, isomeric_smiles = result$smiles,
    inchi = result$inchi, molecular_formula = NA_character_, monoisotopic_mass = NA_real_,
    molecular_weight = NA_real_, hmdb_id = NA_character_, kegg_id = NA_character_,
    chebi_id = NA_character_, lipidmaps_id = NA_character_, kingdom = NA_character_,
    superclass = NA_character_, class = NA_character_, subclass = NA_character_,
    direct_parent = NA_character_, alternative_parents_json = NA_character_,
    match_evidence_json = jsonlite::toJSON(list(
      query_type = result$query_type, query_value = result$query_value,
      evidence = "CIR-only structure resolution"
    ), auto_unbox = TRUE, null = "null", na = "null"),
    confidence = 0.60,
    cache_entry_fk = result$cache_entry_id,
    classification_status = "pending", classification_error = NA_character_,
    classyfire_cache_entry_fk = NA_integer_
  )
}
