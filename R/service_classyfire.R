classyfire_base_urls <- function() {
  configured <- getOption("mlb.classyfire_base_urls")
  configured %||% c("https://classyfire.wishartlab.com", "http://classyfire.wishartlab.com")
}

classyfire_name <- function(x) {
  if (is.null(x)) return(NA_character_)
  if (is.list(x) && !is.null(x$name)) return(as.character(x$name[[1L]] %||% NA_character_))
  if (is.character(x) && length(x)) return(as.character(x[[1L]]))
  NA_character_
}

parse_classyfire_response <- function(json) {
  if (is.null(json)) return(NULL)
  alternative <- json$alternative_parents %||% list()
  if (is.data.frame(alternative)) alternative <- split(alternative, seq_len(nrow(alternative)))
  alternative_names <- vapply(alternative, classyfire_name, character(1L))
  alternative_names <- alternative_names[!is.na(alternative_names) & nzchar(alternative_names)]
  list(
    kingdom = classyfire_name(json$kingdom),
    superclass = classyfire_name(json$superclass),
    class = classyfire_name(json$class),
    subclass = classyfire_name(json$subclass),
    direct_parent = classyfire_name(json$direct_parent),
    alternative_parents_json = jsonlite::toJSON(alternative_names, auto_unbox = FALSE, na = "null")
  )
}

classyfire_lookup <- function(project_root, conn, inchikey, refresh = FALSE, transport = NULL) {
  last_response <- NULL
  if (!isTRUE(refresh)) {
    for (base_url in classyfire_base_urls()) {
      scheme <- if (startsWith(tolower(base_url), "https://")) "https" else "http"
      query_type <- paste0("inchikey_", scheme)
      normalized <- normalize_api_query(query_type, inchikey)
      entry <- db_get_api_cache_entry(conn, "classyfire", query_type, normalized)
      if (!valid_cached_api_entry(project_root, entry)) next
      url <- paste0(sub("/+$", "", base_url), "/entities/", api_path_component(toupper(inchikey)), ".json")
      response <- cached_api_get(project_root, conn, "classyfire", query_type, inchikey, url, transport = transport)
      parsed <- parse_classyfire_response(api_response_json(response))
      if (!is.null(parsed)) {
        parsed$status <- "complete"
        parsed$error <- NA_character_
        parsed$cache_entry_id <- response$cache_entry_id
        parsed$scheme <- scheme
        return(parsed)
      }
    }
  }
  for (base_url in classyfire_base_urls()) {
    scheme <- if (startsWith(tolower(base_url), "https://")) "https" else "http"
    url <- paste0(sub("/+$", "", base_url), "/entities/", api_path_component(toupper(inchikey)), ".json")
    response <- cached_api_get(
      project_root, conn, "classyfire", paste0("inchikey_", scheme), inchikey, url,
      refresh = refresh, transport = transport
    )
    last_response <- response
    parsed <- parse_classyfire_response(api_response_json(response))
    if (!is.null(parsed)) {
      parsed$status <- "complete"
      parsed$error <- NA_character_
      parsed$cache_entry_id <- response$cache_entry_id
      parsed$scheme <- scheme
      return(parsed)
    }
  }
  list(
    status = "failed", error = last_response$error_message %||% "ClassyFire did not return a parseable result.",
    cache_entry_id = last_response$cache_entry_id %||% NA_integer_,
    kingdom = NA_character_, superclass = NA_character_, class = NA_character_,
    subclass = NA_character_, direct_parent = NA_character_, alternative_parents_json = "[]"
  )
}
