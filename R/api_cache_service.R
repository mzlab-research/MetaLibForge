normalize_api_query <- function(query_type, query_value) {
  value <- trimws(as.character(query_value %||% ""))
  if (grepl("inchikey", query_type, ignore.case = TRUE)) return(toupper(value))
  if (grepl("(^|_)cid($|_)", query_type, ignore.case = TRUE, perl = TRUE)) return(value)
  tolower(gsub("[[:space:]]+", " ", value))
}

api_response_raw <- function(content) {
  if (is.raw(content)) return(content)
  charToRaw(enc2utf8(paste(as.character(content %||% ""), collapse = "")))
}

default_api_transport <- function(url) {
  response <- httr2::request(url) |>
    httr2::req_headers(
      Accept = "application/json, text/plain;q=0.9, */*;q=0.5",
      `User-Agent` = "metaLibForge/0.1.0"
    ) |>
    httr2::req_timeout(30) |>
    httr2::req_error(is_error = function(resp) FALSE) |>
    httr2::req_perform()
  list(
    status_code = httr2::resp_status(response),
    content = httr2::resp_body_raw(response),
    content_type = httr2::resp_header(response, "content-type") %||% NA_character_,
    url = httr2::resp_url(response)
  )
}

normalize_transport_response <- function(response, requested_url) {
  if (!is.list(response)) stop("API transport must return a list.", call. = FALSE)
  status <- suppressWarnings(as.integer(response$status_code %||% 200L))
  if (length(status) != 1L || is.na(status)) status <- 0L
  list(
    status_code = status,
    content = api_response_raw(response$content %||% raw()),
    content_type = db_text(response$content_type),
    url = as.character(response$url %||% requested_url),
    error_message = db_text(response$error_message)
  )
}

api_cache_relative_path <- function(provider, query_type, normalized_query, content_type = NULL) {
  extension <- if (!is.null(content_type) && grepl("json", content_type, ignore.case = TRUE)) "json" else "txt"
  key <- digest::digest(
    paste(provider, query_type, normalized_query, sep = "|"),
    algo = "sha256", serialize = FALSE
  )
  gsub("\\\\", "/", file.path("cache", provider, paste0(key, ".", extension)))
}

valid_cached_api_entry <- function(project_root, entry) {
  if (!nrow(entry) || is.na(entry$response_relative_path[[1L]]) || !nzchar(entry$response_relative_path[[1L]])) return(FALSE)
  status <- entry$status_code[[1L]]
  if (is.na(status) || status < 200L || status >= 300L) return(FALSE)
  path <- file.path(project_root, entry$response_relative_path[[1L]])
  if (!file.exists(path)) return(FALSE)
  expected <- entry$response_checksum_sha256[[1L]]
  is.na(expected) || identical(digest::digest(file = path, algo = "sha256"), expected)
}

write_api_cache_response <- function(project_root, relative_path, content) {
  absolute_path <- file.path(project_root, relative_path)
  dir.create(dirname(absolute_path), recursive = TRUE, showWarnings = FALSE)
  temporary_path <- paste0(absolute_path, ".downloading")
  if (file.exists(temporary_path)) unlink(temporary_path, force = TRUE)
  connection <- file(temporary_path, open = "wb")
  on.exit(close(connection), add = TRUE)
  writeBin(content, connection)
  close(connection)
  on.exit(NULL, add = FALSE)
  if (file.exists(absolute_path)) unlink(absolute_path, force = TRUE)
  if (!file.rename(temporary_path, absolute_path)) {
    unlink(temporary_path, force = TRUE)
    stop("Cannot finish writing the API response cache.", call. = FALSE)
  }
  list(
    path = absolute_path,
    checksum = digest::digest(file = absolute_path, algo = "sha256")
  )
}

cached_api_get <- function(project_root, conn, provider, query_type, query_value, url,
                           refresh = FALSE, transport = NULL) {
  if (!provider %in% c("pubchem", "cir", "classyfire")) stop("Unsupported API provider.", call. = FALSE)
  normalized_query <- normalize_api_query(query_type, query_value)
  entry <- db_get_api_cache_entry(conn, provider, query_type, normalized_query)
  now <- utc_now()
  if (!isTRUE(refresh) && valid_cached_api_entry(project_root, entry)) {
    db_touch_api_cache_entry(conn, entry$id[[1L]], now)
    path <- file.path(project_root, entry$response_relative_path[[1L]])
    return(list(
      cache_entry_id = entry$id[[1L]], provider = provider, query_type = query_type,
      normalized_query = normalized_query, status_code = entry$status_code[[1L]],
      content = readBin(path, what = "raw", n = file.info(path)$size),
      content_type = entry$response_content_type[[1L]], request_url = entry$request_url[[1L]],
      relative_path = entry$response_relative_path[[1L]], from_cache = TRUE,
      error_message = entry$error_message[[1L]]
    ))
  }

  transport <- transport %||% default_api_transport
  response <- tryCatch(
    normalize_transport_response(transport(url), url),
    error = function(e) list(
      status_code = 0L, content = charToRaw(conditionMessage(e)), content_type = "text/plain",
      url = url, error_message = conditionMessage(e)
    )
  )
  relative_path <- api_cache_relative_path(provider, query_type, normalized_query, response$content_type)
  written <- write_api_cache_response(project_root, relative_path, response$content)
  error_message <- response$error_message
  if (is.null(error_message) && (response$status_code < 200L || response$status_code >= 300L)) {
    error_message <- paste0("HTTP ", response$status_code)
  }
  cache_id <- db_upsert_api_cache_entry(conn, list(
    provider = provider,
    query_type = query_type,
    normalized_query = normalized_query,
    request_url = response$url,
    status_code = response$status_code,
    response_relative_path = relative_path,
    response_checksum_sha256 = written$checksum,
    response_content_type = response$content_type,
    retrieved_at = now,
    last_accessed_at = now,
    error_message = db_text(error_message),
    created_at = now,
    updated_at = now
  ))
  list(
    cache_entry_id = cache_id, provider = provider, query_type = query_type,
    normalized_query = normalized_query, status_code = response$status_code,
    content = response$content, content_type = response$content_type, request_url = response$url,
    relative_path = relative_path, from_cache = FALSE, error_message = db_text(error_message)
  )
}

api_response_text <- function(response) {
  if (!length(response$content)) return("")
  enc2utf8(rawToChar(response$content))
}

api_response_json <- function(response) {
  if (response$status_code < 200L || response$status_code >= 300L) return(NULL)
  text <- api_response_text(response)
  if (!nzchar(trimws(text))) return(NULL)
  tryCatch(jsonlite::fromJSON(text, simplifyVector = FALSE), error = function(e) NULL)
}
