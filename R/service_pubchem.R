pubchem_base_url <- function() {
  sub("/+$", "", getOption("mlb.pubchem_base_url", "https://pubchem.ncbi.nlm.nih.gov/rest/pug"))
}

api_path_component <- function(x) {
  curl::curl_escape(as.character(x))
}

pubchem_property_names <- function() {
  paste(c(
    "Title", "IUPACName", "CanonicalSMILES", "IsomericSMILES", "InChI", "InChIKey",
    "MolecularFormula", "MonoisotopicMass", "MolecularWeight"
  ), collapse = ",")
}

pubchem_cid_lookup <- function(project_root, conn, namespace, query_value, refresh = FALSE, transport = NULL) {
  url <- paste0(
    pubchem_base_url(), "/compound/", namespace, "/", api_path_component(query_value), "/cids/JSON"
  )
  response <- cached_api_get(
    project_root, conn, "pubchem", paste0("cids_", namespace), query_value, url,
    refresh = refresh, transport = transport
  )
  json <- api_response_json(response)
  cids <- unlist(json$IdentifierList$CID %||% list(), use.names = FALSE)
  cids <- unique(as.character(cids[!is.na(cids)]))
  list(cids = cids, response = response)
}

pubchem_property_lookup <- function(project_root, conn, cid, refresh = FALSE, transport = NULL) {
  url <- paste0(
    pubchem_base_url(), "/compound/cid/", api_path_component(cid), "/property/",
    pubchem_property_names(), "/JSON"
  )
  response <- cached_api_get(
    project_root, conn, "pubchem", "properties_cid", cid, url,
    refresh = refresh, transport = transport
  )
  json <- api_response_json(response)
  properties <- json$PropertyTable$Properties %||% list()
  if (is.data.frame(properties)) properties <- split(properties, seq_len(nrow(properties)))
  property <- if (length(properties)) properties[[1L]] else NULL
  list(property = property, response = response)
}

pubchem_synonym_lookup <- function(project_root, conn, cid, refresh = FALSE, transport = NULL) {
  url <- paste0(pubchem_base_url(), "/compound/cid/", api_path_component(cid), "/synonyms/JSON")
  response <- cached_api_get(
    project_root, conn, "pubchem", "synonyms_cid", cid, url,
    refresh = refresh, transport = transport
  )
  json <- api_response_json(response)
  information <- json$InformationList$Information %||% list()
  if (is.data.frame(information)) information <- split(information, seq_len(nrow(information)))
  synonyms <- if (length(information)) unlist(information[[1L]]$Synonym %||% list(), use.names = FALSE) else character()
  list(synonyms = unique(as.character(synonyms)), response = response)
}

first_regex_match <- function(values, pattern, transform = identity) {
  values <- as.character(values %||% character())
  matched <- regmatches(values, regexpr(pattern, values, perl = TRUE, ignore.case = TRUE))
  matched <- matched[nzchar(matched)]
  if (!length(matched)) return(NA_character_)
  transform(matched[[1L]])
}

pubchem_external_ids <- function(synonyms) {
  cas_matches <- unique(unlist(regmatches(
    as.character(synonyms %||% character()),
    gregexpr("(?<![0-9])[0-9]{2,7}-[0-9]{2}-[0-9](?![0-9])", as.character(synonyms %||% character()), perl = TRUE)
  ), use.names = FALSE))
  cas_matches <- cas_matches[nzchar(cas_matches)]
  valid_cas <- cas_matches[vapply(cas_matches, valid_cas_number, logical(1L))]
  list(
    cas_id = if (length(valid_cas)) valid_cas[[1L]] else NA_character_,
    hmdb_id = first_regex_match(synonyms, "HMDB[0-9]{7,11}", toupper),
    kegg_id = first_regex_match(synonyms, "(?:KEGG[[:space:]:-]*)?C[0-9]{5}", function(x) toupper(sub("^.*?(C[0-9]{5})$", "\\1", x, perl = TRUE))),
    chebi_id = first_regex_match(synonyms, "CHEBI[:[:space:]-]*[0-9]+", function(x) paste0("CHEBI:", sub("^.*?([0-9]+)$", "\\1", x, perl = TRUE))),
    lipidmaps_id = first_regex_match(synonyms, "LM[A-Z]{2}[0-9A-Z]{8,}", toupper)
  )
}

pubchem_scalar <- function(x, default = NA_character_) {
  if (is.null(x) || !length(x) || is.na(x[[1L]])) default else as.character(x[[1L]])
}

pubchem_numeric <- function(x) {
  value <- suppressWarnings(as.numeric(pubchem_scalar(x)))
  if (length(value) != 1L || !is.finite(value)) NA_real_ else value
}

parse_pubchem_candidate <- function(property, synonyms, cache_entry_id, query_type, query_value,
                                    confidence, evidence = list()) {
  if (is.null(property)) return(NULL)
  external <- pubchem_external_ids(synonyms)
  canonical <- property$CanonicalSMILES %||% property$ConnectivitySMILES %||% property$SMILES
  isomeric <- property$IsomericSMILES %||% property$SMILES
  cid <- pubchem_scalar(property$CID)
  list(
    provider = "pubchem",
    source_identifier = cid,
    preferred_name = pubchem_scalar(property$Title, pubchem_scalar(property$IUPACName)),
    synonym = if (length(synonyms)) paste(utils::head(synonyms, 20L), collapse = "; ") else NA_character_,
    synonyms_json = jsonlite::toJSON(synonyms, auto_unbox = FALSE, na = "null"),
    cas_id = external$cas_id,
    pubchem_cid = cid,
    inchikey = pubchem_scalar(property$InChIKey),
    canonical_smiles = pubchem_scalar(canonical),
    isomeric_smiles = pubchem_scalar(isomeric),
    inchi = pubchem_scalar(property$InChI),
    molecular_formula = pubchem_scalar(property$MolecularFormula),
    monoisotopic_mass = pubchem_numeric(property$MonoisotopicMass),
    molecular_weight = pubchem_numeric(property$MolecularWeight),
    hmdb_id = external$hmdb_id,
    kegg_id = external$kegg_id,
    chebi_id = external$chebi_id,
    lipidmaps_id = external$lipidmaps_id,
    kingdom = NA_character_, superclass = NA_character_, class = NA_character_,
    subclass = NA_character_, direct_parent = NA_character_, alternative_parents_json = NA_character_,
    match_evidence_json = jsonlite::toJSON(c(
      list(query_type = query_type, query_value = query_value), evidence
    ), auto_unbox = TRUE, null = "null", na = "null"),
    confidence = confidence,
    cache_entry_fk = cache_entry_id,
    classification_status = "pending",
    classification_error = NA_character_,
    classyfire_cache_entry_fk = NA_integer_
  )
}

pubchem_query_plan <- function(query_type, query_value) {
  namespace <- switch(
    query_type,
    pubchem_cid = "cid",
    inchikey = "inchikey",
    smiles = "smiles",
    cas_id = "name",
    name = "name",
    synonym = "name",
    stop("Unsupported PubChem query type: ", query_type, call. = FALSE)
  )
  base_confidence <- switch(
    query_type,
    inchikey = 1.00,
    pubchem_cid = 0.98,
    smiles = 0.97,
    cas_id = 0.88,
    name = 0.80,
    synonym = 0.72
  )
  list(namespace = namespace, confidence = base_confidence, query_value = query_value)
}

pubchem_resolve <- function(project_root, conn, query_type, query_value, refresh = FALSE,
                            transport = NULL, max_candidates = Inf, evidence = list()) {
  plan <- pubchem_query_plan(query_type, query_value)
  if (identical(plan$namespace, "cid")) {
    cids <- as.character(query_value)
    lookup_response <- NULL
  } else {
    lookup <- pubchem_cid_lookup(
      project_root, conn, plan$namespace, query_value,
      refresh = refresh, transport = transport
    )
    cids <- lookup$cids
    lookup_response <- lookup$response
  }
  returned_count <- length(cids)
  if (is.finite(max_candidates) && returned_count > max_candidates) cids <- utils::head(cids, max_candidates)
  candidates <- list()
  for (cid in cids) {
    property <- pubchem_property_lookup(project_root, conn, cid, refresh = refresh, transport = transport)
    if (is.null(property$property)) next
    synonyms <- pubchem_synonym_lookup(project_root, conn, cid, refresh = refresh, transport = transport)
    confidence <- if (returned_count > 1L) min(plan$confidence, 0.60) else plan$confidence
    candidates[[length(candidates) + 1L]] <- parse_pubchem_candidate(
      property$property, synonyms$synonyms, property$response$cache_entry_id,
      query_type, query_value, confidence,
      c(evidence, list(returned_candidate_count = returned_count, candidates_truncated = is.finite(max_candidates) && returned_count > max_candidates))
    )
  }
  list(
    candidates = candidates,
    query_type = query_type,
    query_value = query_value,
    provider = "pubchem",
    lookup_response = lookup_response,
    returned_count = returned_count
  )
}
