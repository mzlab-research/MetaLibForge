validate_project_name <- function(name) {
  value <- trim_to_null(name)
  if (is.null(value)) stop("Project name cannot be empty.", call. = FALSE)
  if (nchar(value, type = "chars") > 120L) stop("Project name cannot exceed 120 characters.", call. = FALSE)
  value
}

validate_ion_modes <- function(ion_modes) {
  values <- unique(as.character(ion_modes %||% character()))
  allowed <- c("positive", "negative")
  if (!length(values)) stop("Select at least one acquisition mode.", call. = FALSE)
  if (any(!values %in% allowed)) stop("Invalid acquisition mode.", call. = FALSE)
  allowed[allowed %in% values]
}

empty_gradient <- function() {
  data.frame(
    time_min = numeric(),
    mobile_phase_a_percent = numeric(),
    mobile_phase_b_percent = numeric(),
    flow_rate_ml_min = numeric(),
    stringsAsFactors = FALSE
  )
}

validate_gradient <- function(gradient) {
  if (is.null(gradient) || !nrow(gradient)) return(empty_gradient())
  required <- c("time_min", "mobile_phase_a_percent", "mobile_phase_b_percent", "flow_rate_ml_min")
  if (!all(required %in% names(gradient))) stop("Gradient table fields are incomplete.", call. = FALSE)
  result <- gradient[, required, drop = FALSE]
  for (column in required) result[[column]] <- suppressWarnings(as.numeric(result[[column]]))
  result <- result[!is.na(result$time_min), , drop = FALSE]
  if (!nrow(result)) return(empty_gradient())
  if (any(!is.finite(result$time_min)) || any(result$time_min < 0)) stop("Gradient time must be a number ≥ 0.", call. = FALSE)
  if (is.unsorted(result$time_min, strictly = FALSE)) stop("Gradient times must be in increasing order.", call. = FALSE)
  if (anyDuplicated(result$time_min)) stop("Gradient times cannot be duplicated.", call. = FALSE)
  if (any(!is.finite(result$mobile_phase_a_percent)) || any(!is.finite(result$mobile_phase_b_percent))) {
    stop("Gradient A% and B% are required.", call. = FALSE)
  }
  if (any(result$mobile_phase_a_percent < 0 | result$mobile_phase_a_percent > 100) ||
      any(result$mobile_phase_b_percent < 0 | result$mobile_phase_b_percent > 100)) {
    stop("Gradient percentages must be between 0 and 100.", call. = FALSE)
  }
  if (any(abs(result$mobile_phase_a_percent + result$mobile_phase_b_percent - 100) >= 0.001)) {
    stop("A% + B% at each gradient point must equal 100.", call. = FALSE)
  }
  if (any(!is.na(result$flow_rate_ml_min) & result$flow_rate_ml_min <= 0)) {
    stop("Gradient flow must be > 0.", call. = FALSE)
  }
  rownames(result) <- NULL
  result
}

validate_ms_range <- function(method, prefix) {
  min_name <- paste0(prefix, "_min_mz")
  max_name <- paste0(prefix, "_max_mz")
  minimum <- method[[min_name]] %||% NULL
  maximum <- method[[max_name]] %||% NULL
  has_minimum <- !is.null(minimum) && length(minimum) && !is.na(minimum[[1L]])
  has_maximum <- !is.null(maximum) && length(maximum) && !is.na(maximum[[1L]])
  if (has_minimum && has_maximum && as.numeric(minimum) >= as.numeric(maximum)) {
    stop(toupper(prefix), " scan-range minimum must be less than maximum.", call. = FALSE)
  }
  invisible(TRUE)
}
