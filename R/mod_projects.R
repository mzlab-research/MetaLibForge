mod_projects_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::div(
    class = "projects-page",
    shiny::div(
      class = "page-heading",
      shiny::div(
        shiny::h1("Projects"),
        shiny::p("Create or open an LC–MS method project and manage its project-level library.")
      ),
      shiny::uiOutput(ns("current_project_badge"))
    ),
    bslib::layout_sidebar(
      sidebar = bslib::sidebar(
        width = 350,
        open = "always",
        bslib::accordion(
          id = ns("project_actions"),
          open = "open_project_panel",
          bslib::accordion_panel(
            title = "Existing projects",
            value = "open_project_panel",
            icon = shiny::icon("folder-open"),
            shiny::uiOutput(ns("available_projects"))
          ),
          bslib::accordion_panel(
            title = "New project",
            value = "new_project_panel",
            icon = shiny::icon("folder-plus"),
            shiny::textInput(ns("new_name"), "Project name *", placeholder = "e.g. HILIC Polar Metabolites"),
            shiny::textInput(ns("new_code"), "Project code", placeholder = "Optional"),
            shiny::textAreaInput(ns("new_description"), "Project description", rows = 2, placeholder = "Method purpose, sample scope, etc."),
            shiny::checkboxGroupInput(
              ns("new_modes"), "Acquisition mode *",
              choices = c("ESI positive" = "positive", "ESI negative" = "negative"),
              selected = c("positive", "negative"), inline = TRUE
            ),
            shiny::actionButton(ns("create_project"), "Create and open", class = "btn-primary w-100", icon = shiny::icon("plus"))
          )
        )
      ),
      shiny::uiOutput(ns("workspace"))
    )
  )
}

mod_projects_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    current <- shiny::reactiveVal(NULL)
    recent_refresh <- shiny::reactiveVal(0L)
    default_projects_directory()

    show_error <- function(e) {
      shiny::showNotification(conditionMessage(e), type = "error", duration = 8)
    }

    refresh_current <- function(path) {
      snapshot <- open_project(path)
      current(snapshot)
      recent_refresh(recent_refresh() + 1L)
      invisible(snapshot)
    }

    shiny::observe({
      rows <- list_available_projects()
      if (!nrow(rows) && is.null(shiny::isolate(current()))) {
        bslib::accordion_panel_open("project_actions", "new_project_panel", session = session)
      }
    })

    shiny::observeEvent(input$jump_lc_method, {
      bslib::nav_select("project_tabs", "LC method", session = session)
    })
    shiny::observeEvent(input$jump_ms_method, {
      bslib::nav_select("project_tabs", "MS method", session = session)
    })
    shiny::observeEvent(input$jump_compounds, {
      bslib::nav_select("main_navigation", "Compounds", session = session$rootScope())
    })
    shiny::observeEvent(input$jump_raw_files, {
      bslib::nav_select("main_navigation", "Raw Files", session = session$rootScope())
    })
    shiny::observeEvent(input$jump_library, {
      bslib::nav_select("main_navigation", "Library", session = session$rootScope())
    })

    output$current_project_badge <- shiny::renderUI({
      snapshot <- current()
      if (is.null(snapshot)) {
        shiny::span(class = "project-status empty", shiny::icon("circle"), "No project open")
      } else {
        shiny::span(
          class = "project-status active",
          shiny::icon("circle-check"),
          snapshot$project$name[[1L]]
        )
      }
    })

    output$available_projects <- shiny::renderUI({
      recent_refresh()
      rows <- list_available_projects()
      if (!nrow(rows)) return(shiny::p(class = "text-muted small", "No projects yet. They will appear here after you create one."))
      choices <- stats::setNames(rows$path, rows$label)
      shiny::tagList(
        shiny::selectInput(ns("available_project_path"), "Choose project", choices = choices, selectize = FALSE),
        shiny::actionButton(ns("open_project"), "Open project", class = "btn-outline-primary w-100", icon = shiny::icon("folder-open"))
      )
    })

    shiny::observeEvent(input$create_project, {
      tryCatch({
        snapshot <- create_project(
          parent_directory = default_projects_directory(),
          name = input$new_name,
          description = input$new_description,
          project_code = input$new_code,
          ion_modes = input$new_modes
        )
        current(snapshot)
        recent_refresh(recent_refresh() + 1L)
        shiny::showNotification("Project created. You can now fill in LC and MS method fields.", type = "message")
      }, error = show_error)
    })

    shiny::observeEvent(input$open_project, {
      path <- input$available_project_path %||% ""
      if (!nzchar(path)) {
        shiny::showNotification("Select a project first.", type = "warning")
        return()
      }
      tryCatch({
        refresh_current(path)
        shiny::showNotification("Project opened.", type = "message")
      }, error = show_error)
    })

    output$workspace <- shiny::renderUI({
      snapshot <- current()
      if (is.null(snapshot)) return(empty_project_workspace())
      project_workspace_ui(ns, snapshot)
    })

    shiny::observeEvent(current(), {
      snapshot <- current()
      if (is.null(snapshot)) return()
      session$onFlushed(function() populate_project_inputs(session, snapshot), once = TRUE)
    }, ignoreInit = FALSE)

    shiny::observeEvent(input$reload_project, {
      snapshot <- current()
      if (is.null(snapshot)) return()
      tryCatch({
        refresh_current(snapshot$root)
        shiny::showNotification("Project reloaded from disk.", type = "message")
      }, error = show_error)
    })

    shiny::observeEvent(input$close_project, {
      current(NULL)
      shiny::showNotification("Project closed.", type = "message")
    })

    shiny::observeEvent(input$save_project_metadata, {
      snapshot <- current()
      if (is.null(snapshot)) return()
      tryCatch({
        current(update_project_metadata(
          snapshot$root,
          name = input$project_name,
          description = input$project_description,
          project_code = input$project_code
        ))
        shiny::showNotification("Project details saved.", type = "message")
      }, error = show_error)
    })

    save_method_from_inputs <- function() {
      snapshot <- current()
      if (is.null(snapshot)) return()
      tryCatch({
        modes <- input$method_modes
        if (!length(modes)) stop("Select at least one acquisition mode.", call. = FALSE)
        lc_methods <- list()
        gradients <- list()
        for (mode in modes) {
          lc_methods[[mode]] <- collect_lc_method_inputs(input, mode)
          gradients[[mode]] <- parse_gradient_text(input[[paste0(mode, "_gradient_text")]])
        }
        method <- list(lc_shared_across_ion_modes = isTRUE(input$lc_shared_across_ion_modes))
        methods <- list()
        for (mode in modes) methods[[mode]] <- collect_ms_method_inputs(input, mode)
        current(save_method_configuration(
          snapshot$root, method, modes, gradients[[modes[[1L]]]], methods,
          lc_methods = lc_methods, gradients = gradients
        ))
        shiny::showNotification("Analytical method saved.", type = "message")
      }, error = show_error)
    }

    shiny::observeEvent(input$save_method_lc, save_method_from_inputs())
    shiny::observeEvent(input$save_method_ms, save_method_from_inputs())

    shiny::observeEvent(input$copy_lc_to_other_polarity, {
      from <- selected_polarity_tab(input$lc_method_tabs)
      to <- if (identical(from, "positive")) "negative" else "positive"
      copy_polarity_form_inputs(session, input, from, to, lc_method_field_names(), include_gradient = TRUE)
      shiny::showNotification("Copied the LC method to the other polarity.", type = "message")
    })

    shiny::observeEvent(input$copy_ms_to_other_polarity, {
      from <- selected_polarity_tab(input$ms_method_tabs)
      to <- if (identical(from, "positive")) "negative" else "positive"
      copy_polarity_form_inputs(session, input, from, to, ms_polarity_copy_fields(), include_gradient = FALSE)
      shiny::showNotification("Copied the MS method to the other polarity. Adducts were left unchanged.", type = "message")
    })

    for (mode in c("positive", "negative")) {
      local({
        current_mode <- mode
        output[[paste0(current_mode, "_gradient_preview")]] <- shiny::renderTable({
          tryCatch(
            parse_gradient_text(input[[paste0(current_mode, "_gradient_text")]]),
            error = function(e) empty_gradient()
          )
        }, digits = 3, striped = TRUE, bordered = FALSE, spacing = "s")
      })
    }

    invisible(list(
      current_project = shiny::reactive(current()),
      refresh_project = function() {
        snapshot <- current()
        if (is.null(snapshot)) return(NULL)
        refresh_current(snapshot$root)
      }
    ))
  })
}

empty_project_workspace <- function() {
  shiny::div(
    class = "empty-workspace",
    shiny::div(class = "empty-workspace-icon", shiny::icon("folder-tree")),
    shiny::h2("Select or create a project"),
    shiny::p("Choose an existing project on the left, or open 'New project' to create a fresh method-specific spectral library."),
    shiny::p(class = "text-muted small", "Each project uses an isolated directory and SQLite database bound to one LC–MS analytical method.")
  )
}

project_workspace_ui <- function(ns, snapshot) {
  locked <- isTRUE(as.logical(snapshot$project$method_locked[[1L]]))
  bslib::navset_card_tab(
    id = ns("project_tabs"),
    full_screen = TRUE,
    bslib::nav_panel(
      "Overview",
      project_overview_ui(ns, snapshot, locked)
    ),
    bslib::nav_panel(
      "Project details",
      project_metadata_ui(ns)
    ),
    bslib::nav_panel(
      "LC method",
      method_lc_ui(ns, locked)
    ),
    bslib::nav_panel(
      "MS method",
      method_ms_ui(ns, locked)
    )
  )
}

project_overview_ui <- function(ns, snapshot, locked) {
  counts <- snapshot$counts
  shiny::div(
    class = "workspace-content",
    shiny::div(
      class = if (locked) "method-lock-banner locked" else "method-lock-banner editable",
      shiny::div(class = "lock-icon", shiny::icon(if (locked) "lock" else "pen-to-square")),
      shiny::div(
        shiny::strong(if (locked) "Analytical method locked" else "Step 1: Check LC & MS method · Step 2: Import compounds"),
        shiny::p(if (locked) {
          "This project already has committed compounds. Critical LC–MS method fields cannot change; continue importing standards or processing raw data."
        } else {
          "No compounds are committed yet. Configure your LC and MS method first; the method locks automatically when the first compound batch is committed."
        })
      ),
      shiny::div(
        class = "toolbar-actions ms-auto",
        if (!locked) shiny::actionButton(ns("jump_lc_method"), "Configure LC", class = "btn-outline-primary btn-sm", icon = shiny::icon("sliders")) else NULL,
        if (!locked) shiny::actionButton(ns("jump_ms_method"), "Configure MS", class = "btn-outline-primary btn-sm", icon = shiny::icon("wave-square")) else NULL,
        shiny::actionButton(ns("jump_compounds"), "Continue to Compounds", class = "btn-primary btn-sm", icon = shiny::icon("arrow-right")),
        if (locked) shiny::actionButton(ns("jump_raw_files"), "Raw Files", class = "btn-outline-secondary btn-sm", icon = shiny::icon("file-waveform")) else NULL,
        if (counts$library_compounds > 0) shiny::actionButton(ns("jump_library"), "Library", class = "btn-outline-success btn-sm", icon = shiny::icon("book-open")) else NULL
      )
    ),
    shiny::div(
      class = "overview-toolbar",
      shiny::div(
        shiny::h3(snapshot$project$name[[1L]]),
        shiny::code(snapshot$project$project_id[[1L]]),
        shiny::span(class = "path-label", snapshot$root)
      ),
      shiny::div(
        class = "toolbar-actions",
        shiny::actionButton(ns("reload_project"), "Reload", class = "btn-outline-secondary btn-sm", icon = shiny::icon("rotate")),
        shiny::actionButton(ns("close_project"), "Close project", class = "btn-outline-danger btn-sm", icon = shiny::icon("xmark"))
      )
    ),
    shiny::div(
      class = "metric-grid",
      metric_card("Committed compounds", counts$compounds, "flask"),
      metric_card("Ion targets", counts$ion_targets, "bullseye"),
      metric_card("Raw files", counts$raw_files, "file-waveform"),
      metric_card("Library spectra", counts$ms2_spectra, "chart-column"),
      metric_card("In library", counts$library_compounds, "book-open"),
      metric_card("Without MS2", counts$compounds_without_library_spectra, "circle-exclamation")
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        bslib::card_header("Analytical method summary"),
        bslib::card_body(
          summary_row("Acquisition mode", paste(mode_labels(snapshot$ion_modes), collapse = " / ")),
          summary_row("Column", paste(na_blank(snapshot$method$column_manufacturer[[1L]]), na_blank(snapshot$method$column_name[[1L]]))),
          summary_row("Stationary phase", na_blank(snapshot$method$column_chemistry[[1L]])),
          summary_row("Runtime", display_number(snapshot$method$runtime_min[[1L]], " min")),
          summary_row("Gradient steps", nrow(snapshot$gradient))
        )
      ),
      bslib::card(
        bslib::card_header("Project info"),
        bslib::card_body(
          summary_row("Project code", na_blank(snapshot$project$project_code[[1L]])),
          summary_row("Description", na_blank(snapshot$project$description[[1L]])),
          summary_row("Created", substr(snapshot$project$created_at[[1L]] %||% "", 1L, 10L)),
          summary_row("Last updated", substr(snapshot$project$updated_at[[1L]] %||% "", 1L, 10L))
        )
      )
    )
  )
}

project_metadata_ui <- function(ns) {
  shiny::div(
    class = "workspace-content form-narrow",
    shiny::h3("Project details"),
    shiny::p(class = "text-muted", "These fields are not critical method parameters and remain editable after the method is locked."),
    shiny::textInput(ns("project_name"), "Project name *"),
    shiny::textInput(ns("project_code"), "Project code"),
    shiny::textAreaInput(ns("project_description"), "Project description", rows = 5),
    shiny::actionButton(ns("save_project_metadata"), "Save project details", class = "btn-primary", icon = shiny::icon("floppy-disk"))
  )
}

method_lc_ui <- function(ns, locked) {
  shiny::div(
    class = "workspace-content",
    lock_notice(locked),
    shiny::tags$fieldset(
      disabled = if (locked) "disabled" else NULL,
      shiny::h3("Column and LC method"),
      shiny::checkboxInput(ns("lc_shared_across_ion_modes"), "Positive and negative share LC (RT comparable)", value = FALSE),
      shiny::p(class = "text-muted small", "When checked, positive and negative RT are calibrated together; with separate LC, positive and negative RT are not comparable."),
      if (!locked) shiny::actionButton(
        ns("copy_lc_to_other_polarity"), "Same for both polarities",
        icon = shiny::icon("copy"), class = "btn-outline-primary"
      ),
      shiny::p(class = "text-muted small", "If LC is the same in both ion modes, fill one side then copy it. This does not change the RT-comparability checkbox."),
      bslib::navset_card_tab(
        id = ns("lc_method_tabs"),
        bslib::nav_panel("ESI positive", value = "positive", lc_method_fields(ns, "positive")),
        bslib::nav_panel("ESI negative", value = "negative", lc_method_fields(ns, "negative"))
      ),
      if (!locked) shiny::actionButton(ns("save_method_lc"), "Save LC & MS method", class = "btn-primary", icon = shiny::icon("floppy-disk"))
    )
  )
}

method_ms_ui <- function(ns, locked) {
  shiny::div(
    class = "workspace-content",
    lock_notice(locked),
    shiny::tags$fieldset(
      disabled = if (locked) "disabled" else NULL,
      shiny::h3("Acquisition modes and MS methods"),
      shiny::checkboxGroupInput(
        ns("method_modes"), "Project acquisition modes",
        choices = c("ESI positive" = "positive", "ESI negative" = "negative"),
        selected = c("positive", "negative"), inline = TRUE
      ),
      if (!locked) shiny::actionButton(
        ns("copy_ms_to_other_polarity"), "Same for both polarities",
        icon = shiny::icon("copy"), class = "btn-outline-primary"
      ),
      shiny::p(class = "text-muted small", "Copies the selected ion-mode MS form onto the other polarity. Adducts are not copied."),
      bslib::navset_card_tab(
        id = ns("ms_method_tabs"),
        bslib::nav_panel("ESI positive", value = "positive", ms_method_fields(ns, "positive")),
        bslib::nav_panel("ESI negative", value = "negative", ms_method_fields(ns, "negative"))
      ),
      shiny::p(class = "text-muted small mt-3", "Unchecked ion modes will not save their MS method."),
      if (!locked) shiny::actionButton(ns("save_method_ms"), "Save LC & MS method", class = "btn-primary", icon = shiny::icon("floppy-disk"))
    )
  )
}

lc_method_fields <- function(ns, mode) {
  prefix <- paste0(mode, "_")
  shiny::div(
    class = "lc-method-form",
    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      shiny::textInput(ns(paste0(prefix, "column_manufacturer")), "Column manufacturer"),
      shiny::textInput(ns(paste0(prefix, "column_name")), "Column model"),
      shiny::textInput(ns(paste0(prefix, "column_chemistry")), "Stationary phase / column type")
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      shiny::numericInput(ns(paste0(prefix, "column_length_mm")), "Column length (mm)", value = NA, min = 0),
      shiny::numericInput(ns(paste0(prefix, "column_internal_diameter_mm")), "I.D. (mm)", value = NA, min = 0),
      shiny::numericInput(ns(paste0(prefix, "particle_size_um")), "Particle size (µm)", value = NA, min = 0),
      shiny::numericInput(ns(paste0(prefix, "column_temperature_c")), "Column temp (°C)", value = NA)
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      shiny::textAreaInput(ns(paste0(prefix, "mobile_phase_a")), "Mobile phase A", rows = 2),
      shiny::textAreaInput(ns(paste0(prefix, "mobile_phase_b")), "Mobile phase B", rows = 2)
    ),
    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      shiny::numericInput(ns(paste0(prefix, "flow_rate_ml_min")), "Default flow (mL/min)", value = NA, min = 0),
      shiny::numericInput(ns(paste0(prefix, "injection_volume_ul")), "Injection volume (µL)", value = NA, min = 0),
      shiny::numericInput(ns(paste0(prefix, "runtime_min")), "Total runtime (min)", value = NA, min = 0)
    ),
    shiny::hr(),
    shiny::h4("LC gradient"),
    shiny::p(class = "text-muted", "Fill each row as: time, A%, B%, flow at that time. Do not delete the header row."),
    bslib::layout_columns(
      col_widths = c(5, 7),
      shiny::textAreaInput(
        ns(paste0(prefix, "gradient_text")), NULL, rows = 10,
        value = "time_min,A_percent,B_percent,flow_ml_min\n0,95,5,0.3\n10,5,95,0.3"
      ),
      bslib::card(
        bslib::card_header("Gradient preview"),
        bslib::card_body(shiny::tableOutput(ns(paste0(prefix, "gradient_preview"))))
      )
    ),
    shiny::tags$details(
      class = "review-advanced-details",
      shiny::tags$summary("Optional LC method notes"),
      shiny::textAreaInput(ns(paste0(prefix, "notes")), "Method notes", rows = 2)
    )
  )
}

ms_method_fields <- function(ns, mode) {
  prefix <- paste0(mode, "_")
  catalog <- ion_target_adduct_catalog(mode)
  shiny::div(
    class = "ms-method-form",
    bslib::layout_columns(
      col_widths = c(4, 4, 4),
      shiny::textInput(ns(paste0(prefix, "instrument_manufacturer")), "Instrument manufacturer"),
      shiny::textInput(ns(paste0(prefix, "instrument_model")), "Instrument model"),
      shiny::selectInput(
        ns(paste0(prefix, "acquisition_type")), "Acquisition type",
        choices = c("Unspecified" = "", "DDA" = "DDA", "DIA" = "DIA", "PRM" = "PRM", "Targeted MS2" = "Targeted MS2", "Other" = "Other")
      )
    ),
    shiny::checkboxGroupInput(
      ns(paste0(mode, "_adducts")),
      "Adducts",
      choices = stats::setNames(rownames(catalog), catalog$label),
      selected = rownames(catalog)[catalog$default],
      inline = TRUE
    ),
    shiny::p(class = "text-muted small", rmassbank_adduct_annotation_note()),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      shiny::numericInput(ns(paste0(prefix, "ms1_min_mz")), "MS1 min m/z", NA, min = 0),
      shiny::numericInput(ns(paste0(prefix, "ms1_max_mz")), "MS1 max m/z", NA, min = 0),
      shiny::numericInput(ns(paste0(prefix, "ms2_min_mz")), "MS2 min m/z", NA, min = 0),
      shiny::numericInput(ns(paste0(prefix, "ms2_max_mz")), "MS2 max m/z", NA, min = 0)
    ),
    bslib::layout_columns(
      col_widths = c(3, 3, 3, 3),
      shiny::numericInput(ns(paste0(prefix, "ms1_resolution")), "MS1 resolution", NA, min = 0),
      shiny::numericInput(ns(paste0(prefix, "ms2_resolution")), "MS2 resolution", NA, min = 0),
      shiny::textInput(ns(paste0(prefix, "collision_energy")), "Collision energy", placeholder = "e.g. 20, 40, 60 NCE"),
      shiny::numericInput(ns(paste0(prefix, "isolation_window_mz")), "Isolation window (m/z)", NA, min = 0)
    ),
    shiny::tags$details(
      class = "review-advanced-details",
      shiny::tags$summary("Optional ion-source JSON & MS notes"),
      bslib::layout_columns(
        col_widths = c(6, 6),
        shiny::textAreaInput(ns(paste0(prefix, "source_parameters_json")), "Ion source parameters (JSON, optional)", rows = 3),
        shiny::textAreaInput(ns(paste0(prefix, "notes")), "MS method notes", rows = 3)
      )
    )
  )
}

lock_notice <- function(locked) {
  if (!locked) return(NULL)
  shiny::div(
    class = "alert alert-warning d-flex align-items-start gap-2",
    shiny::icon("lock"),
    shiny::div(shiny::strong("Method locked."), " This page is read-only because the project already has committed compounds.")
  )
}

metric_card <- function(label, value, icon) {
  shiny::div(
    class = "metric-card",
    shiny::div(class = "metric-icon", shiny::icon(icon)),
    shiny::div(shiny::span(class = "metric-value", format(value, big.mark = ",")), shiny::span(class = "metric-label", label))
  )
}

summary_row <- function(label, value) {
  value <- as.character(value %||% "")
  if (!nzchar(trimws(value)) || identical(value, "NA")) value <- "—"
  shiny::div(class = "summary-row", shiny::span(label), shiny::strong(value))
}

mode_labels <- function(modes) {
  unname(c(positive = "ESI+", negative = "ESI-")[modes])
}

na_blank <- function(x) {
  if (is.null(x) || length(x) == 0L || is.na(x[[1L]])) "" else as.character(x[[1L]])
}

display_number <- function(x, suffix = "") {
  if (is.null(x) || length(x) == 0L || is.na(x[[1L]])) "—" else paste0(format(x[[1L]], trim = TRUE), suffix)
}

numeric_input_value <- function(x) {
  if (is.null(x) || length(x) == 0L || is.na(x[[1L]])) NA_real_ else as.numeric(x[[1L]])
}

format_gradient_text <- function(gradient) {
  header <- "time_min,A_percent,B_percent,flow_ml_min"
  if (is.null(gradient) || !nrow(gradient)) return(header)
  rows <- vapply(seq_len(nrow(gradient)), function(i) {
    paste(
      gradient$time_min[[i]], gradient$mobile_phase_a_percent[[i]],
      gradient$mobile_phase_b_percent[[i]],
      if (is.na(gradient$flow_rate_ml_min[[i]])) "" else gradient$flow_rate_ml_min[[i]],
      sep = ","
    )
  }, character(1L))
  paste(c(header, rows), collapse = "\n")
}

parse_gradient_text <- function(text) {
  text <- trimws(text %||% "")
  if (!nzchar(text) || identical(text, "time_min,A_percent,B_percent,flow_ml_min")) return(empty_gradient())
  connection <- textConnection(text)
  on.exit(close(connection), add = TRUE)
  parsed <- utils::read.csv(connection, check.names = FALSE, stringsAsFactors = FALSE, strip.white = TRUE)
  if (ncol(parsed) != 4L) stop("The gradient table must have 4 columns.", call. = FALSE)
  names(parsed) <- c("time_min", "mobile_phase_a_percent", "mobile_phase_b_percent", "flow_rate_ml_min")
  validate_gradient(parsed)
}

populate_project_inputs <- function(session, snapshot) {
  project <- snapshot$project
  method <- snapshot$method
  shiny::updateTextInput(session, "project_name", value = na_blank(project$name))
  shiny::updateTextInput(session, "project_code", value = na_blank(project$project_code))
  shiny::updateTextAreaInput(session, "project_description", value = na_blank(project$description))
  shiny::updateCheckboxGroupInput(session, "method_modes", selected = snapshot$ion_modes)
  shiny::updateCheckboxInput(
    session, "lc_shared_across_ion_modes",
    value = identical(as.integer(method$lc_shared_across_ion_modes[[1L]]), 1L)
  )

  for (mode in c("positive", "negative")) {
    lc <- snapshot$lc_methods[[mode]]
    if (is.null(lc) || (is.data.frame(lc) && !nrow(lc))) lc <- method
    for (field in c("column_manufacturer", "column_name", "column_chemistry")) {
      shiny::updateTextInput(session, paste0(mode, "_", field), value = na_blank(lc[[field]]))
    }
    for (field in c("mobile_phase_a", "mobile_phase_b", "notes")) {
      shiny::updateTextAreaInput(session, paste0(mode, "_", field), value = na_blank(lc[[field]]))
    }
    for (field in c("column_length_mm", "column_internal_diameter_mm", "particle_size_um", "column_temperature_c", "flow_rate_ml_min", "injection_volume_ul", "runtime_min")) {
      shiny::updateNumericInput(session, paste0(mode, "_", field), value = numeric_input_value(lc[[field]]))
    }
    grad <- snapshot$gradients[[mode]]
    if (is.null(grad) || !nrow(grad)) grad <- snapshot$gradient
    shiny::updateTextAreaInput(session, paste0(mode, "_gradient_text"), value = format_gradient_text(grad))
  }

  for (mode in c("positive", "negative")) {
    ms <- snapshot$ms_methods[[mode]]
    if (is.null(ms) || !nrow(ms)) ms <- default_ms_method(mode)
    for (field in c("instrument_manufacturer", "instrument_model")) {
      shiny::updateTextInput(session, paste0(mode, "_", field), value = na_blank(ms[[field]]))
    }
    shiny::updateSelectInput(session, paste0(mode, "_acquisition_type"), selected = na_blank(ms$acquisition_type))
    for (field in c("ms1_min_mz", "ms1_max_mz", "ms2_min_mz", "ms2_max_mz", "ms1_resolution", "ms2_resolution", "isolation_window_mz")) {
      shiny::updateNumericInput(session, paste0(mode, "_", field), value = numeric_input_value(ms[[field]]))
    }
    for (field in c("collision_energy", "source_parameters_json", "notes")) {
      updater <- if (field == "collision_energy") shiny::updateTextInput else shiny::updateTextAreaInput
      updater(session, paste0(mode, "_", field), value = na_blank(ms[[field]]))
    }
    shiny::updateCheckboxGroupInput(session, paste0(mode, "_adducts"), selected = method_adducts(ms))
  }
}

collect_lc_method_inputs <- function(input, mode) {
  fields <- lc_method_field_names()
  values <- lapply(fields, function(field) input[[paste0(mode, "_", field)]])
  names(values) <- fields
  values
}

collect_ms_method_inputs <- function(input, mode) {
  fields <- c(
    "instrument_manufacturer", "instrument_model", "acquisition_type",
    "ms1_min_mz", "ms1_max_mz", "ms2_min_mz", "ms2_max_mz",
    "ms1_resolution", "ms2_resolution", "collision_energy", "isolation_window_mz",
    "source_parameters_json", "notes"
  )
  values <- lapply(fields, function(field) input[[paste0(mode, "_", field)]])
  names(values) <- fields
  values$ion_mode <- mode
  values$adducts <- input[[paste0(mode, "_adducts")]]
  values
}

selected_polarity_tab <- function(value, default = "positive") {
  value <- tolower(as.character(value %||% default)[[1L]])
  if (grepl("negative", value, fixed = TRUE)) "negative" else "positive"
}

copy_polarity_form_inputs <- function(session, input, from_mode, to_mode, fields, include_gradient = FALSE) {
  numeric_fields <- c(
    "column_length_mm", "column_internal_diameter_mm", "particle_size_um", "column_temperature_c",
    "flow_rate_ml_min", "injection_volume_ul", "runtime_min",
    "ms1_min_mz", "ms1_max_mz", "ms2_min_mz", "ms2_max_mz",
    "ms1_resolution", "ms2_resolution", "isolation_window_mz"
  )
  textarea_fields <- c("mobile_phase_a", "mobile_phase_b", "notes", "source_parameters_json")
  select_fields <- c("acquisition_type")
  for (field in fields) {
    value <- input[[paste0(from_mode, "_", field)]]
    id <- paste0(to_mode, "_", field)
    if (field %in% numeric_fields) {
      shiny::updateNumericInput(session, id, value = value)
    } else if (field %in% textarea_fields) {
      shiny::updateTextAreaInput(session, id, value = value %||% "")
    } else if (field %in% select_fields) {
      shiny::updateSelectInput(session, id, selected = value %||% "")
    } else {
      shiny::updateTextInput(session, id, value = value %||% "")
    }
  }
  if (isTRUE(include_gradient)) {
    shiny::updateTextAreaInput(
      session, paste0(to_mode, "_gradient_text"),
      value = input[[paste0(from_mode, "_gradient_text")]] %||% ""
    )
  }
}
