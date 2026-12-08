project_required_directories <- function() {
  c(
    "raw/positive",
    "raw/negative",
    "spectra",
    "cache/pubchem",
    "cache/cir",
    "cache/classyfire",
    "cache/rmassbank",
    "cache/eic",
    "imports",
    "exports",
    "backups",
    "logs"
  )
}

create_project_directories <- function(project_root) {
  if (file.exists(project_root) && !dir.exists(project_root)) {
    stop("The project path exists and is not a directory.", call. = FALSE)
  }
  if (dir.exists(project_root) && length(list.files(project_root, all.files = TRUE, no.. = TRUE))) {
    stop("The project directory must be empty: ", project_root, call. = FALSE)
  }

  dir.create(project_root, recursive = TRUE, showWarnings = FALSE)
  for (relative_path in project_required_directories()) {
    dir.create(file.path(project_root, relative_path), recursive = TRUE, showWarnings = FALSE)
  }
  invisible(normalize_project_path(project_root))
}

project_manifest_path <- function(project_root) {
  file.path(normalize_project_path(project_root), "project.yml")
}

project_manifest_formats <- function() {
  c("metaLibForge-project", "metabolite-library-builder-project")
}

write_project_manifest <- function(project_root, project_id, name, created_at) {
  manifest <- list(
    format = "metaLibForge-project",
    format_version = 1L,
    project_id = project_id,
    name = name,
    database = "project.sqlite",
    created_at = created_at
  )
  yaml::write_yaml(manifest, project_manifest_path(project_root))
  invisible(manifest)
}

read_project_manifest <- function(project_root) {
  path <- file.path(normalize_project_path(project_root), "project.yml")
  if (!file.exists(path)) stop("The selected directory is not a valid project: project.yml is missing.", call. = FALSE)
  manifest <- yaml::read_yaml(path)
  required <- c("format", "format_version", "project_id", "database")
  missing <- required[vapply(required, function(x) is.null(manifest[[x]]), logical(1L))]
  if (length(missing)) stop("Project config is missing field: ", paste(missing, collapse = ", "), call. = FALSE)
  if (!as.character(manifest$format) %in% project_manifest_formats()) {
    stop("Unrecognized project format.", call. = FALSE)
  }
  if (!identical(as.integer(manifest$format_version), 1L)) {
    stop("Unsupported project format version: ", manifest$format_version, call. = FALSE)
  }
  if (!identical(as.character(manifest$database), "project.sqlite")) {
    stop("The project database path must be project.sqlite.", call. = FALSE)
  }
  manifest
}

app_data_directory <- function() {
  root <- getOption("mlb.app_root", normalizePath(getwd(), winslash = "/", mustWork = TRUE))
  path <- file.path(root, "app_data")
  if (!dir.exists(path)) dir.create(path, recursive = TRUE)
  path
}

default_projects_directory <- function() {
  path <- file.path(app_data_directory(), "projects")
  if (!dir.exists(path)) dir.create(path, recursive = TRUE)
  path
}

empty_available_projects <- function() {
  data.frame(name = character(), path = character(), label = character(), stringsAsFactors = FALSE)
}

list_available_projects <- function(parent_directory = default_projects_directory()) {
  if (!dir.exists(parent_directory)) return(empty_available_projects())
  folders <- list.files(parent_directory, full.names = TRUE)
  folders <- folders[dir.exists(folders)]
  rows <- lapply(folders, function(path) {
    tryCatch({
      if (!file.exists(file.path(path, "project.sqlite"))) return(NULL)
      manifest <- read_project_manifest(path)
      name <- as.character(manifest$name %||% basename(path))
      if (!nzchar(name)) name <- basename(path)
      data.frame(
        name = name,
        path = normalize_project_path(path, must_work = TRUE),
        folder = basename(path),
        stringsAsFactors = FALSE
      )
    }, error = function(e) NULL)
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(empty_available_projects())
  result <- do.call(rbind, rows)
  duplicated_name <- duplicated(result$name) | duplicated(result$name, fromLast = TRUE)
  result$label <- ifelse(duplicated_name, paste0(result$name, " (", result$folder, ")"), result$name)
  result[order(result$label), c("name", "path", "label"), drop = FALSE]
}

recent_projects_path <- function() {
  file.path(app_data_directory(), "recent_projects.yml")
}

load_recent_projects <- function() {
  path <- recent_projects_path()
  if (!file.exists(path)) return(data.frame(path = character(), opened_at = character()))
  records <- yaml::read_yaml(path) %||% list()
  if (!length(records)) return(data.frame(path = character(), opened_at = character()))
  result <- do.call(rbind, lapply(records, function(x) {
    data.frame(path = x$path %||% "", opened_at = x$opened_at %||% "", stringsAsFactors = FALSE)
  }))
  result <- result[nzchar(result$path) & dir.exists(result$path), , drop = FALSE]
  result[order(result$opened_at, decreasing = TRUE), , drop = FALSE]
}

remember_recent_project <- function(project_root, limit = 10L) {
  project_root <- normalize_project_path(project_root)
  recent <- load_recent_projects()
  recent <- recent[recent$path != project_root, , drop = FALSE]
  recent <- rbind(
    data.frame(path = project_root, opened_at = utc_now(), stringsAsFactors = FALSE),
    recent
  )
  recent <- head(recent, limit)
  yaml::write_yaml(
    lapply(seq_len(nrow(recent)), function(i) as.list(recent[i, , drop = FALSE])),
    recent_projects_path()
  )
  invisible(recent)
}
