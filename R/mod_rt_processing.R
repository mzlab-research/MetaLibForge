mod_rt_processing_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "rt-processing-page", shiny::uiOutput(ns("page")))
}

mod_rt_processing_server <- function(id, current_project, refresh_project = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    local_refresh <- shiny::reactiveVal(0L)
    last_project_root <- shiny::reactiveVal(NULL)

    project <- shiny::reactive({
      local_refresh()
      value <- current_project()
      if (is.null(value)) NULL else project_snapshot(value$root)
    })

    shiny::observeEvent(current_project(), {
      value <- current_project()
      root <- if (is.null(value)) NULL else value$root
      if (identical(root, last_project_root())) return()
      last_project_root(root)
      local_refresh(local_refresh() + 1L)
    }, ignoreInit = FALSE)

    active_mode <- shiny::reactive({
      snapshot <- project()
      shiny::req(snapshot)
      mode <- input$ion_mode %||% snapshot$ion_modes[[1L]]
      if (!mode %in% snapshot$ion_modes) snapshot$ion_modes[[1L]] else mode
    })

    ion_mode_arg <- shiny::reactive({
      snapshot <- project()
      shiny::req(snapshot)
      rt_processing_ion_mode_arg(snapshot, input$ion_mode)
    })

    shiny::observeEvent(input$ion_mode, {
      snapshot <- project()
      if (is.null(snapshot) || method_lc_is_shared(snapshot)) return()
      mode <- input$ion_mode
      if (!mode %in% c("positive", "negative")) return()
      batches <- list_raw_file_import_batches(snapshot$root)
      selected <- rt_batch_for_ion_mode(batches, input$import_batch_id %||% "", mode)
      if (!nzchar(selected) || identical(selected, input$import_batch_id %||% "")) return()
      shiny::updateSelectInput(session, "import_batch_id", selected = selected)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$import_batch_id, {
      snapshot <- project()
      if (is.null(snapshot) || !nzchar(input$import_batch_id %||% "")) return()
      batches <- list_raw_file_import_batches(snapshot$root)
      row <- batches[batches$batch_id == input$import_batch_id, , drop = FALSE]
      if (nrow(row)) shiny::updateTextInput(session, "batch_name", value = row$name[[1L]])
    }, ignoreInit = FALSE)

    summaries <- shiny::reactive({
      snapshot <- project()
      shiny::req(snapshot)
      batch_id <- trim_to_null(input$import_batch_id)
      if (is.null(batch_id)) return(rt_empty_compound_summaries())
      rt_compound_summaries(snapshot$root, ion_mode_arg(), batch_id)
    })

    result <- shiny::reactive({
      snapshot <- project()
      shiny::req(snapshot)
      batch_id <- trim_to_null(input$import_batch_id)
      if (is.null(batch_id)) {
        return(list(
          run = data.frame(),
          calibration = data.frame(),
          unified = data.frame(),
          observations = data.frame()
        ))
      }
      rt_processing_result(snapshot$root, ion_mode_arg(), batch_id)
    })

    shiny::observeEvent(input$go_projects, {
      bslib::nav_select("main_navigation", "Projects", session = session$rootScope())
    })
    shiny::observeEvent(input$open_ms2_processing, {
      bslib::nav_select("main_navigation", "MS2 Processing", session = session$rootScope())
    })

    output$page <- shiny::renderUI({
      snapshot <- project()
      if (is.null(snapshot)) return(rt_processing_empty_ui(ns))
      rt_processing_workspace_ui(ns, snapshot)
    })

    output$mode_selector <- shiny::renderUI({
      snapshot <- project()
      choices <- stats::setNames(
        snapshot$ion_modes,
        ifelse(snapshot$ion_modes == "positive", "ESI Positive", "ESI Negative")
      )
      shiny::radioButtons(ns("ion_mode"), NULL, choices = choices, selected = active_mode(), inline = TRUE)
    })

    output$summary_cards <- shiny::renderUI({
      rows <- summaries()
      run <- result()$run
      is_count <- sum(rows$is_internal_standard == 1L)
      analyte_count <- sum(rows$is_internal_standard == 0L)
      model <- if (nrow(run)) run$calibration_type[[1L]] else "—"
      shiny::tagList(
        if (nrow(run)) shiny::div(
          class = "validation-routing-banner ready mb-3",
          shiny::div(
            shiny::icon("circle-check"),
            shiny::div(
              shiny::strong(paste0("RT processing complete (", model, ")")),
              shiny::p("Unified retention times are ready for this batch. Proceed to MS2 Processing next.")
            )
          ),
          shiny::div(
            class = "validation-routing-actions",
            shiny::actionButton(ns("open_ms2_processing"), "Continue to MS2 Processing", class = "btn-success btn-sm", icon = shiny::icon("arrow-right"))
          )
        ) else NULL,
        shiny::div(
          class = "rt-processing-summary-grid",
          raw_summary_card("Accepted compounds", nrow(rows), "flask"),
          raw_summary_card("IS", is_count, "crosshairs", if (is_count) "success" else "warning"),
          raw_summary_card("Analyte", analyte_count, "vial"),
          raw_summary_card("Current model", model, "chart-line", if (nrow(run)) "success" else NULL)
        )
      )
    })

    output$is_table <- DT::renderDT({
      rows <- summaries()
      if (!nrow(rows)) {
        snapshot <- project()
        batches <- if (is.null(snapshot)) data.frame() else list_raw_file_import_batches(snapshot$root)
        message <- rt_no_acceptance_message(batches, input$import_batch_id %||% "", ion_mode_arg() %||% "")
        return(DT::datatable(
          data.frame(Status = message),
          rownames = FALSE, options = list(dom = "t")
        ))
      }
      rows <- rows[order(-rows$is_internal_standard, rows$preferred_name), , drop = FALSE]
      checked <- rows$compound_id[rows$is_internal_standard == 1L]
      if (isTRUE(input$show_is_only)) {
        rows <- rows[rows$is_internal_standard == 1L, , drop = FALSE]
        if (!nrow(rows)) {
          return(DT::datatable(
            data.frame(Status = "No internal standards checked yet. Turn off 'Show checked internal standards only' to select them."),
            rownames = FALSE, options = list(dom = "t")
          ))
        }
      }
      ref_values <- ifelse(is.finite(rows$reference_rt_min), format(round(rows$reference_rt_min, 3), trim = TRUE), "")
      fmt_rt <- function(x) ifelse(is.finite(x), format(round(x, 3), trim = TRUE), "—")
      view <- data.frame(
        Select = sprintf(
          '<input type="checkbox" class="rt-is-checkbox" value="%s"%s aria-label="Select %s">',
          rows$compound_id, ifelse(rows$is_internal_standard == 1L, " checked", ""),
          htmltools::htmlEscape(coalesce_uploaded_name(rows$uploaded_name, rows$preferred_name), attribute = TRUE)
        ),
        `Compound ID` = rows$compound_id,
        `Uploaded name` = coalesce_uploaded_name(rows$uploaded_name, rows$preferred_name),
        `Confirmed name` = rows$preferred_name,
        Adducts = rows$adducts,
        `Reference RT` = sprintf(
          '<input type="text" class="rt-ref-input" data-compound-id="%s" value="%s" aria-label="Reference RT %s">',
          htmltools::htmlEscape(rows$compound_id, attribute = TRUE),
          htmltools::htmlEscape(ref_values, attribute = TRUE),
          htmltools::htmlEscape(rows$preferred_name, attribute = TRUE)
        ),
        `Observed mean` = fmt_rt(rows$observed_rt_mean_min),
        n = rows$observation_count,
        min = fmt_rt(rows$observed_rt_min_min),
        max = fmt_rt(rows$observed_rt_max_min),
        `Δ` = fmt_rt(rows$delta_rt_min),
        check.names = FALSE
      )
      callback <- DT::JS(sprintf(
        "var selected = new Set(%s);\n\
         function publishIsSelection() {\n\
           Shiny.setInputValue('%s', Array.from(selected), {priority: 'event'});\n\
         }\n\
         function publishRefRtMap() {\n\
           var map = {};\n\
           table.rows().nodes().to$().find('input.rt-ref-input').each(function() {\n\
             var id = $(this).attr('data-compound-id');\n\
             if (id) map[id] = $(this).val();\n\
           });\n\
           Shiny.setInputValue('%s', map, {priority: 'event'});\n\
         }\n\
         function redrawChecks() {\n\
           table.rows({page: 'current'}).nodes().to$().find('input.rt-is-checkbox').each(function() {\n\
             $(this).prop('checked', selected.has($(this).val()));\n\
           });\n\
         }\n\
         table.on('change', 'input.rt-is-checkbox', function() {\n\
           var id = $(this).val();\n\
           if ($(this).prop('checked')) selected.add(id); else selected.delete(id);\n\
           publishIsSelection();\n\
         });\n\
         table.on('change', 'input.rt-ref-input', publishRefRtMap);\n\
         table.on('draw', function() { redrawChecks(); publishRefRtMap(); });\n\
         redrawChecks(); publishIsSelection(); publishRefRtMap();",
        as.character(jsonlite::toJSON(unname(checked), auto_unbox = FALSE)),
        ns("is_checked_ids"),
        ns("ref_rt_map")
      ))
      DT::datatable(
        view, rownames = FALSE, escape = FALSE, filter = "top", callback = callback,
        class = "compact stripe hover",
        options = list(
          pageLength = 12, scrollX = TRUE, order = list(),
          columnDefs = list(list(orderable = FALSE, searchable = FALSE, width = "42px", targets = 0))
        )
      )
    }, server = FALSE)

    shiny::observeEvent(input$rename_batch, {
      snapshot <- project()
      if (is.null(snapshot)) return()
      tryCatch({
        rename_raw_file_import_batch(snapshot$root, input$import_batch_id, input$batch_name, actor = "user")
        local_refresh(local_refresh() + 1L)
        shiny::showNotification("Batch renamed.", type = "message")
      }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = 10))
    })

    shiny::observeEvent(input$run_processing, {
      snapshot <- project()
      if (is.null(snapshot)) return()
      batch_id <- trim_to_null(input$import_batch_id)
      if (is.null(batch_id)) {
        shiny::showNotification("Select an experimental batch first.", type = "warning")
        return()
      }
      if (!nrow(summaries())) {
        shiny::showNotification("This batch has no accepted EIC peaks.", type = "warning")
        return()
      }
      ids <- input$is_checked_ids
      ref_map <- rt_finite_reference_map(input$ref_rt_map)
      mode_arg <- ion_mode_arg()
      tryCatch({
        rt_persist_table_edits(snapshot$root, mode_arg, ids, ref_map, actor = "user")
        model <- trim_to_null(input$calibration_model)
        if (is.null(model)) stop("Select a calibration model.", call. = FALSE)
        run <- run_rt_processing(snapshot$root, batch_id, mode_arg, calibration_model = model, actor = "user")
        local_refresh(local_refresh() + 1L)
        if (is.function(refresh_project)) refresh_project()
        shiny::showNotification(
          paste0("RT calibration finished: ", run$calibration_type, ", ", run$is_count, " internal standards, ", run$analyte_count, " analytes."),
          type = "message"
        )
      }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = 10))
    })

    shiny::observeEvent(input$skip_calibration, {
      snapshot <- project()
      if (is.null(snapshot)) return()
      batch_id <- trim_to_null(input$import_batch_id)
      if (is.null(batch_id)) {
        shiny::showNotification("Select an experimental batch first.", type = "warning")
        return()
      }
      if (!nrow(summaries())) {
        shiny::showNotification("This batch has no accepted EIC peaks.", type = "warning")
        return()
      }
      ids <- input$is_checked_ids
      ref_map <- rt_finite_reference_map(input$ref_rt_map)
      mode_arg <- ion_mode_arg()
      tryCatch({
        rt_persist_table_edits(snapshot$root, mode_arg, ids, ref_map, actor = "user")
        run <- run_rt_identity(snapshot$root, batch_id, mode_arg, actor = "user")
        local_refresh(local_refresh() + 1L)
        if (is.function(refresh_project)) refresh_project()
        shiny::showNotification(
          paste0("Skipped RT calibration: ", run$analyte_count, " analytes used the observed mean."),
          type = "message"
        )
      }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = 10))
    })

    output$calibration_plot <- plotly::renderPlotly({
      rows <- result()
      type <- if (nrow(rows$run)) rows$run$calibration_type[[1L]] else NULL
      rt_calibration_plot(rows$calibration, type)
    })

    output$analyte_plot_host <- shiny::renderUI({
      rows <- result()$unified
      n <- if (!nrow(rows)) 0L else sum(as.integer(rows$is_internal_standard) == 0L)
      plotly::plotlyOutput(ns("analyte_plot"), height = paste0(rt_analyte_plot_height(n), "px"))
    })

    output$analyte_plot <- plotly::renderPlotly({
      rows <- result()
      rt_analyte_plot(rows$unified, rows$observations)
    })

    output$result_table <- DT::renderDT({
      rows <- result()$unified
      if (!nrow(rows)) {
        return(DT::datatable(data.frame(Status = "RT calibration has not run yet."), rownames = FALSE, options = list(dom = "t")))
      }
      view <- data.frame(
        `Uploaded name` = coalesce_uploaded_name(rows$uploaded_name, rows$preferred_name),
        `Confirmed name` = rows$preferred_name,
        `Compound ID` = rows$compound_id,
        `Internal standard` = ifelse(rows$is_internal_standard == 1L, "Yes", "No"),
        `Reference RT` = ifelse(is.finite(rows$reference_rt_min), round(rows$reference_rt_min, 3), "—"),
        `Observed mean` = ifelse(is.finite(rows$observed_rt_mean_min), round(rows$observed_rt_mean_min, 3), "—"),
        `Unified RT` = round(rows$unified_rt_min, 3),
        n = rows$observation_count,
        SD = ifelse(is.finite(rows$rt_sd_min), round(rows$rt_sd_min, 3), "—"),
        check.names = FALSE
      )
      DT::datatable(
        view, rownames = FALSE, filter = "top", class = "compact stripe hover",
        options = list(pageLength = 12, scrollX = TRUE, order = list(list(6, "asc")))
      )
    }, server = FALSE)
  })
}

rt_processing_empty_ui <- function(ns = NULL) {
  module_empty_project_ui(
    "clock",
    "Open a Project first",
    "After opening a project, read accepted EIC Review peaks by experimental batch and calibrate to reference RT with this batch's detected project internal standards.",
    ns = ns
  )
}

rt_processing_workspace_ui <- function(ns, snapshot) {
  shared <- method_lc_is_shared(snapshot)
  batches <- list_raw_file_import_batches(snapshot$root)
  if (nrow(batches)) {
    labels <- vapply(seq_len(nrow(batches)), function(i) {
      rt_batch_choice_label(batches$name[[i]], batches$ion_modes[[i]])
    }, character(1L))
    if (any(duplicated(labels))) labels <- paste0(labels, " · ", batches$batch_id)
    batch_choices <- stats::setNames(batches$batch_id, labels)
    selected_batch <- batches$batch_id[[1L]]
    selected_name <- batches$name[[1L]]
  } else {
    batch_choices <- character()
    selected_batch <- character(0)
    selected_name <- ""
  }
  shiny::tagList(
    shiny::div(
      class = "page-heading rt-processing-heading",
      shiny::div(
        shiny::h1("RT Processing"),
        shiny::p("Internal standards are set at project level and used only if detected in this batch. Unified RT is written to the Library; observed peaks outside the method are not changed.")
      ),
      shiny::div(class = "project-status active", shiny::icon("folder-open"), shiny::span(snapshot$project$name[[1L]]))
    ),
    bslib::card(
      class = "rt-mode-card",
      bslib::card_body(
        shiny::div(
          class = "rt-mode-toolbar rt-batch-toolbar",
          shiny::selectInput(ns("import_batch_id"), "Experimental batch", choices = batch_choices, selected = selected_batch),
          shiny::tags$details(
            class = "review-advanced-details rt-rename-drawer",
            shiny::tags$summary("Rename batch"),
            shiny::div(
              class = "rt-rename-controls",
              shiny::textInput(ns("batch_name"), "New batch name", value = selected_name, placeholder = "New name"),
              shiny::actionButton(ns("rename_batch"), "Save name", class = "btn-outline-secondary btn-sm")
            )
          )
        ),
        if (shared) {
          shiny::p(class = "text-muted small", "Positive and negative share LC, so they are calibrated together.")
        } else {
          shiny::div(class = "rt-mode-toolbar", shiny::strong("Ion mode"), shiny::uiOutput(ns("mode_selector")))
        }
      )
    ),
    shiny::uiOutput(ns("summary_cards")),
    bslib::card(
      class = "rt-is-card",
      bslib::card_header(shiny::strong("1. Internal standards")),
      bslib::card_body(
        shiny::p(
          class = "text-muted",
          "Internal standards are set at project level and used for this batch only if they were detected. You can check internal standards and edit Reference RT. Unified RT is written to the Library and does not rewrite observed peaks outside the method."
        ),
        shiny::div(
          class = "rt-processing-actions",
          shiny::selectInput(
            ns("calibration_model"), "Calibration model",
            choices = c(
              "Linear (≥2 IS)" = "linear",
              "Piecewise linear (≥3 IS)" = "piecewise_linear",
              "Shift (≥1 IS)" = "shift"
            ),
            selected = "linear"
          ),
          shiny::actionButton(ns("run_processing"), "Run RT calibration", icon = shiny::icon("play"), class = "btn-primary"),
          shiny::actionButton(ns("skip_calibration"), "Use observed mean RT (skip calibration)", class = "btn-outline-secondary"),
          shiny::checkboxInput(ns("show_is_only"), "Show checked internal standards only", value = FALSE)
        ),
        DT::dataTableOutput(ns("is_table"))
      )
    ),
    bslib::layout_columns(
      col_widths = c(6, 6),
      bslib::card(
        class = "rt-plot-card",
        bslib::card_header(shiny::strong("2. Internal-standard calibration")),
        bslib::card_body(plotly::plotlyOutput(ns("calibration_plot"), height = "360px"))
      ),
      bslib::card(
        class = "rt-plot-card",
        bslib::card_header(shiny::strong("3. Analyte RT Stability Across Time Windows")),
        bslib::card_body(shiny::uiOutput(ns("analyte_plot_host")))
      )
    ),
    bslib::card(
      class = "rt-result-card",
      bslib::card_header(shiny::strong("4. Unified RT")),
      bslib::card_body(DT::dataTableOutput(ns("result_table")))
    )
  )
}

method_lc_is_shared <- function(snapshot) {
  flag <- snapshot$method$lc_shared_across_ion_modes
  length(flag) >= 1L && identical(as.integer(flag[[1L]]), 1L)
}

rt_processing_ion_mode_arg <- function(snapshot, selected_mode = NULL) {
  if (method_lc_is_shared(snapshot)) return(NULL)
  mode <- selected_mode %||% snapshot$ion_modes[[1L]]
  if (!mode %in% snapshot$ion_modes) snapshot$ion_modes[[1L]] else mode
}

rt_batch_ion_modes <- function(value) {
  if (length(value) != 1L || is.na(value) || !nzchar(as.character(value))) return(character())
  modes <- unique(strsplit(as.character(value), ",", fixed = TRUE)[[1L]])
  modes <- modes[modes %in% c("positive", "negative")]
  modes[order(match(modes, c("positive", "negative")))]
}

rt_batch_choice_label <- function(name, ion_modes) {
  modes <- rt_batch_ion_modes(ion_modes)
  mode_label <- if (!length(modes)) "No raw file" else paste(ifelse(modes == "positive", "ESI+", "ESI-"), collapse = " / ")
  paste0(name, " · ", mode_label)
}

rt_batch_for_ion_mode <- function(batches, current_batch_id, ion_mode) {
  current_batch_id <- current_batch_id %||% ""
  if (is.null(batches) || !nrow(batches) || !ion_mode %in% c("positive", "negative")) return(current_batch_id)
  contains <- vapply(batches$ion_modes, function(value) ion_mode %in% rt_batch_ion_modes(value), logical(1L))
  if (any(batches$batch_id == current_batch_id & contains)) return(current_batch_id)
  if (any(contains)) return(batches$batch_id[[which(contains)[[1L]]]])
  current_batch_id
}

rt_no_acceptance_message <- function(batches, current_batch_id, ion_mode) {
  fallback <- "This mode has no accepted EIC peaks. Accept candidate peaks in MS1 EIC Review first."
  if (is.null(batches) || !nrow(batches) || !ion_mode %in% c("positive", "negative")) return(fallback)
  contains <- vapply(batches$ion_modes, function(value) ion_mode %in% rt_batch_ion_modes(value), logical(1L))
  others <- batches[contains & batches$batch_id != (current_batch_id %||% ""), , drop = FALSE]
  if (!nrow(others)) return(fallback)
  mode_name <- if (ion_mode == "negative") "negative" else "positive"
  labels <- vapply(seq_len(nrow(others)), function(i) {
    rt_batch_choice_label(others$name[[i]], others$ion_modes[[i]])
  }, character(1L))
  paste0("This batch has no ", mode_name, " accepted EIC peaks. ", mode_name, " raw files are in '", paste(labels, collapse = ", "), "'.")
}

rt_empty_compound_summaries <- function() {
  data.frame(
    compound_id = character(), preferred_name = character(), uploaded_name = character(), adducts = character(),
    observed_rt_mean_min = numeric(), reference_rt_min = numeric(),
    observation_count = integer(), is_internal_standard = integer(),
    observed_rt_min_min = numeric(), observed_rt_max_min = numeric(),
    delta_rt_min = numeric(), stringsAsFactors = FALSE
  )
}

rt_finite_reference_map <- function(ref_rt_map) {
  if (is.null(ref_rt_map) || !length(ref_rt_map)) return(NULL)
  ids <- names(ref_rt_map)
  if (is.null(ids)) return(NULL)
  values <- suppressWarnings(as.numeric(trimws(as.character(unlist(ref_rt_map, use.names = FALSE)))))
  keep <- nzchar(trimws(as.character(ids))) & is.finite(values)
  if (!any(keep)) return(NULL)
  stats::setNames(values[keep], as.character(ids[keep]))
}

rt_persist_table_edits <- function(project_root, mode_arg, checked_ids, ref_map, actor = "user") {
  if (!is.null(checked_ids)) {
    save_rt_internal_standards(project_root, mode_arg, as.character(checked_ids), actor = actor)
  }
  if (!is.null(ref_map)) {
    save_rt_reference_rts(project_root, mode_arg, ref_map, actor = actor)
  }
  invisible(TRUE)
}

rt_empty_plot <- function(text) {
  plotly::layout(plotly::plot_ly(), annotations = list(list(text = text, showarrow = FALSE)))
}

rt_analyte_plot_height <- function(n) {
  360L
}

rt_calibration_fit_line <- function(calibration, calibration_type = NULL) {
  observed <- as.numeric(calibration$observed_rt_min)
  reference <- as.numeric(calibration$reference_rt_min)
  keep <- is.finite(observed) & is.finite(reference)
  observed <- observed[keep]
  reference <- reference[keep]
  if (!length(observed)) return(list(x = numeric(), y = numeric()))
  ord <- order(observed)
  observed <- observed[ord]
  reference <- reference[ord]
  type <- trim_to_null(calibration_type)
  if (is.null(type) || !type %in% c("shift", "linear", "piecewise_linear")) {
    if (length(observed) == 1L) {
      span <- max(0.5, abs(observed[[1L]]) * 0.2)
      line_x <- c(observed[[1L]] - span, observed[[1L]] + span)
      return(list(x = line_x, y = line_x + (reference[[1L]] - observed[[1L]])))
    }
    return(list(x = observed, y = reference))
  }
  model <- fit_rt_calibration(observed, reference, type)
  x_range <- range(observed)
  span <- max(0.5, diff(x_range) * 0.1)
  if (!is.finite(span) || span <= 0) span <- 0.5
  line_x <- sort(unique(c(
    seq(x_range[[1L]] - span, x_range[[2L]] + span, length.out = 51L),
    observed
  )))
  list(x = line_x, y = apply_rt_calibration(line_x, model))
}

rt_calibration_plot <- function(calibration, calibration_type = NULL) {
  if (!nrow(calibration)) {
    message <- if (identical(calibration_type, "identity")) "No internal-standard calibration this time" else "No calibration result yet"
    return(rt_empty_plot(message))
  }
  hover <- paste0(
    calibration$preferred_name,
    "<br>Observed", round(calibration$observed_rt_min, 3), " min",
    "<br>Reference ", round(calibration$reference_rt_min, 3), " min"
  )
  p <- plotly::plot_ly(
    x = calibration$observed_rt_min, y = calibration$reference_rt_min,
    type = "scatter", mode = "markers", name = "IS",
    marker = list(size = 10, color = "#176B87"),
    text = hover, hoverinfo = "text"
  )
  fit <- rt_calibration_fit_line(calibration, calibration_type)
  line_x <- fit$x
  line_y <- fit$y
  p <- plotly::add_trace(
    p, x = line_x, y = line_y, type = "scatter", mode = "lines", name = "Fit",
    line = list(color = "#C77D14", width = 2), hoverinfo = "skip", inherit = FALSE
  )
  plotly::layout(
    p, title = "IS calibration",
    xaxis = list(title = "Observed RT (min)"),
    yaxis = list(title = "Reference RT (min)"),
    legend = list(orientation = "h"),
    margin = list(t = 40)
  )
}

rt_adaptive_bin_count <- function(n) {
  n <- as.integer(n[[1L]])
  if (is.na(n) || n < 8L) return(1L)
  if (n < 20L) return(2L)
  if (n < 50L) return(3L)
  if (n < 150L) return(4L)
  5L
}

rt_adaptive_time_bins <- function(rt_values) {
  n <- length(rt_values)
  k_target <- rt_adaptive_bin_count(n)
  lo1 <- floor(min(rt_values) * 10) / 10
  hi1 <- ceiling(max(rt_values) * 10) / 10
  if (hi1 <= lo1) hi1 <- lo1 + 0.1
  if (k_target <= 1L) {
    label <- sprintf("%.1f–%.1f min", lo1, hi1)
    return(list(bin_index = rep(1L, n), labels = label, breaks = c(lo1, hi1)))
  }
  probs <- seq(0, 1, length.out = k_target + 1L)
  q_vals <- as.numeric(stats::quantile(rt_values, probs = probs, names = FALSE, type = 7))
  interior_1 <- pmin(pmax(round(q_vals[-c(1L, length(q_vals))], 1), lo1), hi1)
  cand_1 <- sort(unique(c(lo1, interior_1, hi1)))
  digits <- 1L
  breaks <- cand_1
  if (length(cand_1) < k_target + 1L) {
    lo2 <- floor(min(rt_values) * 100) / 100
    hi2 <- ceiling(max(rt_values) * 100) / 100
    if (hi2 <= lo2) hi2 <- lo2 + 0.01
    interior_2 <- pmin(pmax(round(q_vals[-c(1L, length(q_vals))], 2), lo2), hi2)
    cand_2 <- sort(unique(c(lo2, interior_2, hi2)))
    if (length(cand_2) > length(cand_1)) {
      digits <- 2L
      breaks <- cand_2
    }
  }
  while (length(breaks) > 2L) {
    idx_try <- as.integer(cut(rt_values, breaks = breaks, include.lowest = TRUE, right = TRUE))
    counts <- tabulate(idx_try, nbins = length(breaks) - 1L)
    if (all(counts > 0L)) break
    empty_idx <- which(counts == 0L)[[1L]]
    drop_pos <- if (empty_idx < length(breaks) - 1L) empty_idx + 1L else empty_idx
    breaks <- breaks[-drop_pos]
  }
  bin_index <- as.integer(cut(rt_values, breaks = breaks, include.lowest = TRUE, right = TRUE))
  fmt <- paste0("%.", digits, "f–%.", digits, "f min")
  labels <- sprintf(fmt, breaks[-length(breaks)], breaks[-1L])
  list(bin_index = bin_index, labels = labels, breaks = breaks)
}

rt_analyte_plot <- function(unified, observations = NULL) {
  if (!nrow(unified)) return(rt_empty_plot("No unified RT yet"))
  rows <- unified[as.integer(unified$is_internal_standard) == 0L, , drop = FALSE]
  if (!nrow(rows)) return(rt_empty_plot("No analytes"))
  keep <- is.finite(rows$observed_rt_mean_min) & is.finite(rows$unified_rt_min)
  rows <- rows[keep, , drop = FALSE]
  if (!nrow(rows)) return(rt_empty_plot("No finite analyte RT values"))
  if (!"compound_id" %in% names(rows)) rows$compound_id <- rows$preferred_name
  if (!"observation_count" %in% names(rows)) rows$observation_count <- 1L
  rows <- rows[order(rows$unified_rt_min, rows$preferred_name), , drop = FALSE]

  bin_info <- rt_adaptive_time_bins(rows$unified_rt_min)
  rows$bin_index <- bin_info$bin_index
  rows$window_label <- bin_info$labels[rows$bin_index]

  has_obs <- !is.null(observations) && is.data.frame(observations) && nrow(observations) > 0L &&
    "observed_rt_min" %in% names(observations)
  plot_df <- NULL
  if (has_obs) {
    obs <- observations
    if (!"compound_id" %in% names(obs) && "preferred_name" %in% names(obs)) {
      obs$compound_id <- obs$preferred_name
    }
    if ("compound_id" %in% names(obs)) {
      obs <- obs[obs$compound_id %in% rows$compound_id & is.finite(obs$observed_rt_min), , drop = FALSE]
      if (nrow(obs)) {
        idx <- match(obs$compound_id, rows$compound_id)
        obs$preferred_name <- rows$preferred_name[idx]
        obs$observed_rt_mean_min <- rows$observed_rt_mean_min[idx]
        obs$unified_rt_min <- rows$unified_rt_min[idx]
        obs$observation_count <- rows$observation_count[idx]
        obs$bin_index <- rows$bin_index[idx]
        obs$window_label <- rows$window_label[idx]
        obs$deviation_min <- obs$observed_rt_min - obs$observed_rt_mean_min
        if (any(obs$observation_count >= 2L, na.rm = TRUE)) {
          multi <- obs[obs$observation_count >= 2L, , drop = FALSE]
          missing_bins <- setdiff(unique(rows$bin_index), unique(multi$bin_index))
          if (length(missing_bins)) {
            multi <- rbind(multi, obs[obs$bin_index %in% missing_bins, , drop = FALSE])
          }
          plot_df <- multi
        } else {
          plot_df <- obs
        }
      }
    }
  }
  if (is.null(plot_df) || !nrow(plot_df)) {
    plot_df <- data.frame(
      compound_id = rows$compound_id,
      preferred_name = rows$preferred_name,
      observed_rt_min = rows$observed_rt_mean_min,
      observed_rt_mean_min = rows$observed_rt_mean_min,
      unified_rt_min = rows$unified_rt_min,
      observation_count = rows$observation_count,
      bin_index = rows$bin_index,
      window_label = rows$window_label,
      deviation_min = rep(0, nrow(rows)),
      stringsAsFactors = FALSE
    )
  }

  k_bins <- length(bin_info$labels)
  x_lim <- c(0.4, k_bins + 0.6)
  seq_id <- seq_len(nrow(plot_df))
  jitter_x <- plot_df$bin_index + (((seq_id * 0.6180339887) %% 1) - 0.5) * 0.22

  sample_line <- if ("sample_name" %in% names(plot_df)) {
    ifelse(!is.na(plot_df$sample_name) & nzchar(as.character(plot_df$sample_name)),
           paste0("<br>Sample: ", plot_df$sample_name), "")
  } else ""
  adduct_line <- if ("adduct" %in% names(plot_df)) {
    ifelse(!is.na(plot_df$adduct) & nzchar(as.character(plot_df$adduct)),
           paste0("<br>Adduct: ", plot_df$adduct), "")
  } else ""

  hover_txt <- paste0(
    "<b>", plot_df$preferred_name, "</b>",
    sample_line,
    adduct_line,
    "<br>Time window: ", plot_df$window_label,
    "<br>Unified RT: ", round(plot_df$unified_rt_min, 3), " min",
    "<br>Observed RT: ", round(plot_df$observed_rt_min, 3), " min (mean ", round(plot_df$observed_rt_mean_min, 3), " min)",
    "<br>Deviation: ", sprintf("%+.3f min", plot_df$deviation_min)
  )

  has_replicates <- any(rows$observation_count >= 2L, na.rm = TRUE)
  iqr_val <- round(stats::IQR(plot_df$deviation_min, na.rm = TRUE), 3)
  title_txt <- if (has_replicates) {
    paste0("Analyte RT stability (", nrow(rows), " analytes, IQR = ", iqr_val, " min)")
  } else {
    paste0("Analyte RT stability (", nrow(rows), " analytes, single observation)")
  }

  p <- plotly::plot_ly()
  p <- plotly::add_trace(
    p, x = x_lim, y = c(0, 0), type = "scatter", mode = "lines",
    name = "Zero deviation",
    line = list(color = "#94A3B8", width = 1.2, dash = "dash"),
    hoverinfo = "skip", showlegend = FALSE, inherit = FALSE
  )
  p <- plotly::add_trace(
    p, x = plot_df$bin_index, y = plot_df$deviation_min,
    type = "box", name = "Time windows",
    boxpoints = FALSE, width = 0.46,
    fillcolor = "rgba(23, 107, 135, 0.14)",
    line = list(color = "#176B87", width = 1.6),
    hoverinfo = "y", showlegend = FALSE, inherit = FALSE
  )
  p <- plotly::add_trace(
    p, x = jitter_x, y = plot_df$deviation_min,
    type = "scatter", mode = "markers", name = "Observations",
    marker = list(
      size = 6.5, color = "rgba(23, 107, 135, 0.65)",
      line = list(color = "#FFFFFF", width = 0.6)
    ),
    text = hover_txt, hoverinfo = "text", showlegend = FALSE, inherit = FALSE
  )
  plotly::layout(
    p,
    title = title_txt,
    xaxis = list(
      title = "Retention Time Window (Unified RT)",
      range = x_lim,
      tickmode = "array",
      tickvals = seq_len(k_bins),
      ticktext = bin_info$labels,
      zeroline = FALSE
    ),
    yaxis = list(
      title = "Observed − Compound Mean RT (min)",
      zeroline = FALSE
    ),
    showlegend = FALSE,
    margin = list(t = 42, l = 68, r = 20, b = 52),
    hovermode = "closest"
  )
}
