`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L || (is.atomic(x) && length(x) == 1L && is.na(x))) y else x
}

utc_now <- function() {
  format(Sys.time(), tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")
}

trim_to_null <- function(x) {
  if (is.null(x) || length(x) == 0L || is.na(x[[1L]])) return(NULL)
  value <- trimws(as.character(x[[1L]]))
  if (!nzchar(value)) NULL else value
}

coalesce_uploaded_name <- function(uploaded_name, preferred_name) {
  uploaded <- as.character(uploaded_name)
  preferred <- as.character(preferred_name)
  n <- max(length(uploaded), length(preferred), 1L)
  if (!length(uploaded)) uploaded <- rep(NA_character_, n)
  if (!length(preferred)) preferred <- rep(NA_character_, n)
  length(uploaded) <- n
  length(preferred) <- n
  missing <- is.na(uploaded) | !nzchar(trimws(uploaded))
  uploaded[missing] <- preferred[missing]
  uploaded
}

db_text <- function(x) {
  value <- trim_to_null(x)
  if (is.null(value)) NA_character_ else value
}

db_number <- function(x) {
  if (is.null(x) || length(x) == 0L || is.na(x[[1L]])) NA_real_ else as.numeric(x[[1L]])
}

as_db_bool <- function(x) {
  as.integer(isTRUE(x))
}

project_slug <- function(x) {
  value <- trimws(as.character(x %||% ""))
  value <- gsub("[^[:alnum:]_.-]+", "_", value, perl = TRUE)
  value <- gsub("_+", "_", value)
  value <- gsub("^[_.-]+|[_.-]+$", "", value)
  if (!nzchar(value)) "project" else value
}

new_project_public_id <- function() {
  entropy <- paste(
    utc_now(), Sys.getpid(), runif(1L), sample.int(.Machine$integer.max, 1L),
    sep = "|"
  )
  paste0("PRJ", toupper(substr(digest::digest(entropy, algo = "sha256"), 1L, 12L)))
}

normalize_project_path <- function(path, must_work = TRUE) {
  normalizePath(path, winslash = "/", mustWork = must_work)
}

safe_scalar_numeric <- function(x, field, min = -Inf, max = Inf, allow_null = TRUE) {
  if (is.null(x) || length(x) == 0L || is.na(x[[1L]]) || identical(trimws(as.character(x[[1L]])), "")) {
    if (allow_null) return(NULL)
    stop(field, " cannot be empty.", call. = FALSE)
  }
  value <- suppressWarnings(as.numeric(x[[1L]]))
  if (!is.finite(value) || value < min || value > max) {
    stop(field, " must be a number between ", min, " and ", max, ".", call. = FALSE)
  }
  value
}

ms2_centroid_stick_plot <- function(mz, intensity, color = "#176B87", hover = NULL,
                                    labels = NULL, title = NULL, mz_range = NULL) {
  keep <- is.finite(mz) & is.finite(intensity)
  mz <- mz[keep]
  intensity <- intensity[keep]
  if (!length(mz)) {
    return(plotly::layout(plotly::plot_ly(), annotations = list(list(text = "Spectrum has no peaks", showarrow = FALSE))))
  }
  if (length(color) == length(keep)) color <- color[keep]
  if (!is.null(hover) && length(hover) == length(keep)) hover <- hover[keep]
  max_intensity <- max(intensity, na.rm = TRUE)
  relative <- if (max_intensity > 0) intensity / max_intensity * 100 else intensity * 0
  if (is.null(mz_range) || !all(is.finite(mz_range))) mz_range <- range(mz, finite = TRUE)
  pad <- diff(mz_range)
  if (!is.finite(pad) || pad <= 0) pad <- 1
  mz_range <- mz_range + c(-0.02, 0.02) * pad
  groups <- if (length(color) == 1L) rep("all", length(mz)) else as.character(color)
  plot <- plotly::plot_ly()
  for (group in unique(groups)) {
    idx <- groups == group
    x <- as.numeric(rbind(mz[idx], mz[idx], NA_real_))
    y <- as.numeric(rbind(0, relative[idx], NA_real_))
    group_hover <- if (is.null(hover)) NULL else as.character(rbind("", hover[idx], NA_character_))
    plot <- plotly::add_trace(
      plot, x = x, y = y, type = "scatter", mode = "lines",
      line = list(color = if (length(color) == 1L) color else color[idx][[1L]], width = 1.6),
      hoverinfo = if (is.null(group_hover)) "x+y" else "text",
      text = group_hover, name = group, showlegend = FALSE
    )
  }
  if (!is.null(labels) && nrow(labels)) {
    plot <- plotly::add_text(
      plot, data = labels, x = ~mz, y = ~relative_intensity, text = ~label,
      textposition = "top center", textfont = list(size = 9, color = "#176B87"),
      hoverinfo = "skip", inherit = FALSE, showlegend = FALSE
    )
  }
  plotly::layout(
    plot,
    title = if (is.null(title)) NULL else list(text = title, font = list(size = 12)),
    xaxis = list(title = "Fragment m/z", range = mz_range),
    yaxis = list(title = "Relative intensity (%)", range = c(0, 105)),
    margin = list(l = 65, r = 15, t = if (is.null(title)) 15 else 35, b = 50)
  )
}
