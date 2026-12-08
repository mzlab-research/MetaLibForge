project_test_root <- normalizePath(file.path(getwd()), winslash = "/", mustWork = TRUE)
if (!dir.exists(file.path(project_test_root, "R"))) {
  project_test_root <- normalizePath(file.path(getwd(), "..", ".."), winslash = "/", mustWork = TRUE)
}
options(mlb.app_root = project_test_root)

for (file in sort(list.files(file.path(project_test_root, "R"), pattern = "\\.[Rr]$", full.names = TRUE))) {
  source(file, local = FALSE, encoding = "UTF-8")
}

new_test_parent <- function() {
  path <- tempfile("mlb-test-projects-")
  dir.create(path, recursive = TRUE)
  path
}

