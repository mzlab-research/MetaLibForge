next_public_id <- function(conn, entity_type) {
  entity_type <- toupper(trimws(entity_type))
  row <- DBI::dbGetQuery(
    conn,
    "SELECT prefix, next_value, width FROM id_sequences WHERE entity_type = ?",
    params = list(entity_type)
  )
  if (nrow(row) != 1L) stop("Unknown ID type: ", entity_type, call. = FALSE)

  DBI::dbExecute(
    conn,
    "UPDATE id_sequences SET next_value = next_value + 1 WHERE entity_type = ?",
    params = list(entity_type)
  )
  paste0(row$prefix[[1L]], sprintf(paste0("%0", row$width[[1L]], "d"), row$next_value[[1L]]))
}

next_public_ids <- function(conn, entity_type, n) {
  n <- as.integer(n)
  if (is.na(n) || n < 0L) stop("ID count must be a non-negative integer.", call. = FALSE)
  if (!n) return(character())
  entity_type <- toupper(trimws(entity_type))
  row <- DBI::dbGetQuery(
    conn,
    "SELECT prefix, next_value, width FROM id_sequences WHERE entity_type = ?",
    params = list(entity_type)
  )
  if (nrow(row) != 1L) stop("Unknown ID type: ", entity_type, call. = FALSE)
  DBI::dbExecute(
    conn,
    "UPDATE id_sequences SET next_value = next_value + ? WHERE entity_type = ?",
    params = list(n, entity_type)
  )
  values <- seq.int(row$next_value[[1L]], length.out = n)
  paste0(row$prefix[[1L]], sprintf(paste0("%0", row$width[[1L]], "d"), values))
}
