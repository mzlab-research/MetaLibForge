app_ui <- function() {
  bslib::page_navbar(
    title = shiny::tagList(
      shiny::span(class = "app-mark", "MLF"),
      shiny::span("metaLibForge")
    ),
    window_title = "metaLibForge",
    id = "main_navigation",
    theme = bslib::bs_theme(
      version = 5,
      bootswatch = "flatly",
      primary = "#176B87",
      secondary = "#64748B",
      success = "#23856D",
      warning = "#C77D14",
      danger = "#B54444",
      base_font = bslib::font_google("Noto Sans")
    ),
    header = shiny::tagList(
      shiny::tags$head(
        shiny::tags$link(rel = "stylesheet", type = "text/css", href = "app.css")
      ),
      shiny::div(
        id = "global-busy-indicator",
        shiny::icon("spinner"),
        shiny::div(
          class = "global-busy-copy",
          shiny::span("Reading or updating page data, please wait…"),
          shiny::span("This step can take a long time. Please wait.")
        )
      )
    ),
    bslib::nav_panel(
      title = "Projects",
      icon = shiny::icon("folder-open"),
      mod_projects_ui("projects")
    ),
    bslib::nav_panel(
      title = "Compounds",
      icon = shiny::icon("flask"),
      mod_standards_ui("standards")
    ),
    bslib::nav_panel(
      title = "Raw Files",
      icon = shiny::icon("file-waveform"),
      mod_raw_files_ui("raw_files")
    ),
    bslib::nav_panel(
      title = "MS1 EIC Review",
      icon = shiny::icon("chart-line"),
      mod_eic_review_ui("eic_review")
    ),
    bslib::nav_panel(
      title = "RT Processing",
      icon = shiny::icon("clock"),
      mod_rt_processing_ui("rt_processing")
    ),
    bslib::nav_panel(
      title = "MS2 Processing",
      icon = shiny::icon("wave-square"),
      mod_ms2_processing_ui("ms2_processing")
    ),
    bslib::nav_panel(
      title = "Library",
      icon = shiny::icon("book-open"),
      mod_library_ui("library")
    ),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::uiOutput("global_project_badge", container = shiny::span))
  )
}

module_empty_project_ui <- function(icon_name, title, description, ns = NULL) {
  shiny::div(
    class = "empty-workspace",
    shiny::div(
      shiny::div(class = "empty-workspace-icon", shiny::icon(icon_name)),
      shiny::h3(title),
      shiny::p(description),
      if (!is.null(ns)) {
        shiny::actionButton(
          ns("go_projects"), "Go to Projects",
          class = "btn-primary mt-2", icon = shiny::icon("folder-open")
        )
      } else NULL
    )
  )
}

placeholder_page <- function(title, text) {
  shiny::div(
    class = "placeholder-page",
    bslib::card(
      class = "placeholder-card",
      bslib::card_body(
        shiny::div(class = "placeholder-icon", shiny::icon("screwdriver-wrench")),
        shiny::h2(title),
        shiny::p(text),
        shiny::p(class = "text-muted", "This version only opens the first-phase Projects features.")
      )
    )
  )
}
