app_server <- function(input, output, session) {
  projects <- mod_projects_server("projects")

  output$global_project_badge <- shiny::renderUI({
    snap <- projects$current_project()
    if (is.null(snap)) {
      return(shiny::span(
        class = "global-project-pill empty",
        shiny::icon("folder"),
        "No project open"
      ))
    }
    locked <- isTRUE(as.logical(snap$project$method_locked[[1L]]))
    shiny::span(
      class = paste("global-project-pill", if (locked) "locked" else "editable"),
      shiny::icon("folder-open"),
      shiny::strong(snap$project$name[[1L]]),
      shiny::span(
        class = "global-lock-tag",
        shiny::icon(if (locked) "lock" else "lock-open"),
        if (locked) "Method locked" else "Method editable"
      )
    )
  })

  mod_standards_server("standards", projects$current_project, projects$refresh_project)
  mod_raw_files_server("raw_files", projects$current_project, projects$refresh_project)
  mod_eic_review_server("eic_review", projects$current_project, projects$refresh_project)
  mod_rt_processing_server("rt_processing", projects$current_project, projects$refresh_project)
  mod_ms2_processing_server("ms2_processing", projects$current_project, projects$refresh_project)
  mod_library_server("library", projects$current_project, projects$refresh_project)
}
