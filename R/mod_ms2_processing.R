mod_ms2_processing_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "ms2-processing-page", shiny::uiOutput(ns("page")))
}

mod_ms2_processing_server <- function(id, current_project, refresh_project = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    local_refresh <- shiny::reactiveVal(0L)
    last_project_root <- shiny::reactiveVal(NULL)
    active_candidate_id <- shiny::reactiveVal(NULL)

    shiny::observeEvent(input$go_projects, {
      bslib::nav_select("main_navigation", "Projects", session = session$rootScope())
    })
    shiny::observeEvent(input$open_rt_from_ms2, {
      bslib::nav_select("main_navigation", "RT Processing", session = session$rootScope())
    })
    shiny::observeEvent(input$open_library_from_ms2, {
      bslib::nav_select("main_navigation", "Library", session = session$rootScope())
    })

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

    units <- shiny::reactive({
      snapshot <- project()
      shiny::req(snapshot)
      ms2_processing_units(snapshot$root, active_mode())
    })

    output$page <- shiny::renderUI({
      snapshot <- project()
      if (is.null(snapshot)) return(ms2_processing_empty_ui(ns))
      ms2_processing_workspace_ui(ns, snapshot)
    })

    output$mode_selector <- shiny::renderUI({
      snapshot <- project()
      choices <- stats::setNames(
        snapshot$ion_modes,
        ifelse(snapshot$ion_modes == "positive", "ESI Positive", "ESI Negative")
      )
      shiny::radioButtons(ns("ion_mode"), NULL, choices = choices,
                          selected = active_mode(), inline = TRUE)
    })

    output$summary_cards <- shiny::renderUI({
      rows <- units()
      completed <- sum(rows$processing_status == "completed", na.rm = TRUE)
      pending <- ms2_processable_pending_count(rows)
      consensus <- sum(rows$output_type == "consensus", na.rm = TRUE)
      rt_blocked <- nrow(rows) > 0L && any(!ms2_units_rt_ready(rows$rt_ready))
      in_lib <- sum(!is.na(rows$library_entry_id))
      shiny::tagList(
        if (rt_blocked) shiny::div(
          class = "validation-routing-banner blocked mb-3",
          shiny::div(
            shiny::icon("clock"),
            shiny::div(
              shiny::strong("RT Processing has not finished for this batch"),
              shiny::p("Run RT calibration (or choose observed mean RT) in RT Processing before processing MS2 spectra.")
            )
          ),
          shiny::div(
            class = "validation-routing-actions",
            shiny::actionButton(ns("open_rt_from_ms2"), "Go to RT Processing", class = "btn-warning btn-sm", icon = shiny::icon("arrow-left"))
          )
        ) else if (nrow(rows) > 0L && in_lib > 0L && pending == 0L) shiny::div(
          class = "validation-routing-banner ready mb-3",
          shiny::div(
            shiny::icon("circle-check"),
            shiny::div(
              shiny::strong(paste0(in_lib, " processed units written to Library")),
              shiny::p("Browse spectra and export your spectral library bundle on the Library page.")
            )
          ),
          shiny::div(
            class = "validation-routing-actions",
            shiny::actionButton(ns("open_library_from_ms2"), "Continue to Library", class = "btn-success btn-sm", icon = shiny::icon("arrow-right"))
          )
        ) else NULL,
        shiny::div(
          class = "ms2-processing-summary-grid",
          raw_summary_card("Processable candidate peaks", nrow(rows), "wave-square"),
          raw_summary_card("Completed", completed, "circle-check", if (completed) "success" else NULL),
          raw_summary_card("Pending / failed", pending, "clock", if (pending) "warning" else NULL),
          raw_summary_card("Consensus", consensus, "layer-group", if (consensus) "success" else NULL)
        )
      )
    })

    unit_view <- shiny::reactive({
      rows <- units()
      if (!nrow(rows)) return(data.frame(Status = "This mode has no accepted candidate with Source MS2. Finish accept decisions in EIC Review first."))
      data.frame(
        Status = vapply(seq_len(nrow(rows)), function(i) {
          ms2_processing_status_label(rows$processing_status[[i]], rows$qc_status[[i]], rows$rt_ready[[i]])
        }, character(1L)),
        `Library status` = vapply(seq_len(nrow(rows)), function(i) {
          if (!is.na(rows$library_entry_id[[i]])) "In library" else
            if (identical(rows$processing_review_status[[i]], "approved")) "Approved, pending commit" else
            if (identical(rows$processing_review_status[[i]], "excluded")) "Excluded" else "In review"
        }, character(1L)),
        `Candidate ID` = rows$candidate_match_id,
        `Compound ID` = rows$compound_id,
        `Uploaded name` = coalesce_uploaded_name(rows$uploaded_name, rows$preferred_name),
        `Confirmed name` = rows$preferred_name,
        Adduct = rows$adduct,
        `Precursor m/z` = round(rows$theoretical_mz, 6),
        `RT (min)` = round(rows$observed_rt_min, 3),
        Sample = rows$sample_name,
        `Source MS2` = rows$source_ms2_count,
        CE = rows$collision_energies,
        Output = ifelse(is.na(rows$output_type), "—", rows$output_type),
        `Retained peaks` = ifelse(is.na(rows$retained_peak_count), "—", rows$retained_peak_count),
        check.names = FALSE
      )
    })

    output$unit_table <- DT::renderDT({
      view <- unit_view()
      if (identical(names(view), "Status")) return(DT::datatable(view, rownames = FALSE, options = list(dom = "t")))
      rows <- units()
      cur_id <- shiny::isolate(active_candidate_id())
      sel_idx <- which(rows$candidate_match_id == cur_id)
      if (!length(sel_idx)) sel_idx <- 1L
      DT::datatable(
        view, rownames = FALSE,
        selection = list(mode = "single", selected = sel_idx[[1L]], target = "row"),
        filter = "top",
        class = "compact stripe hover",
        options = list(pageLength = 10, scrollX = TRUE, order = list(list(3, "asc")))
      )
    }, server = FALSE)

    shiny::observeEvent(input$unit_table_rows_selected, {
      rows <- units()
      selected <- input$unit_table_rows_selected %||% integer()
      if (nrow(rows) && length(selected) && selected[[1L]] <= nrow(rows)) {
        active_candidate_id(rows$candidate_match_id[[selected[[1L]]]])
      }
    })

    selected_unit <- shiny::reactive({
      rows <- units()
      if (!nrow(rows)) return(NULL)
      cur_id <- active_candidate_id()
      if (!is.null(cur_id) && cur_id %in% rows$candidate_match_id) {
        return(rows[rows$candidate_match_id == cur_id, , drop = FALSE])
      }
      selected <- input$unit_table_rows_selected %||% integer()
      if (length(selected) && selected[[1L]] <= nrow(rows)) return(rows[selected[[1L]], , drop = FALSE])
      rows[1L, , drop = FALSE]
    })

    parameters <- shiny::reactive({
      validate_ms2_processing_parameters(list(
        electronic_noise_enabled = isTRUE(input$electronic_noise_enabled),
        mass_correction_enabled = isTRUE(input$mass_correction_enabled),
        dnf_threshold = input$dnf_threshold,
        minimum_absolute_intensity = input$minimum_absolute_intensity,
        minimum_retained_peaks = input$minimum_retained_peaks,
        warning_retained_peaks = input$warning_retained_peaks,
        protected_top_peaks = input$protected_top_peaks,
        max_abs_mass_correction_ppm = input$max_abs_mass_correction_ppm,
        fragment_tolerance_da = input$fragment_tolerance_da,
        similarity_threshold = input$similarity_threshold,
        consensus_min_fraction = input$consensus_min_fraction
      ))
    })

    shiny::observeEvent(input$run_processing, {
      row <- selected_unit()
      if (is.null(row)) {
        shiny::showNotification("Select a candidate peak first.", type = "warning")
        return()
      }
      if (!ms2_unit_is_rt_ready(row$rt_ready[[1L]])) {
        shiny::showNotification("Finish RT Processing for this batch first", type = "warning")
        return()
      }
      result <- tryCatch({
        shiny::withProgress(message = "MS2 Processing", value = 0.15, {
          run_id <- create_ms2_processing_run(project()$root, row$candidate_match_id[[1L]], parameters(), actor = "user")
          shiny::incProgress(0.25, detail = "Read Source MS2 and run fragment-formula pre-annotation")
          processed <- run_ms2_processing(project()$root, run_id, actor = "user")
          shiny::incProgress(0.6, detail = "Save cleaned spectra and final output")
          processed
        })
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
        NULL
      })
      if (!is.null(result)) {
        local_refresh(local_refresh() + 1L)
        if (is.function(refresh_project)) refresh_project()
        shiny::showNotification(
          paste0("Processing finished: ", if (result$output_type == "consensus") "Generate consensus spectrum" else "Select representative spectrum"),
          type = "message"
        )
      }
    })

    shiny::observeEvent(input$run_pending_processing, {
      rows <- units()
      pending <- ms2_processable_pending_count(rows)
      if (!pending) {
        shiny::showNotification("This mode has no pending or failed units.", type = "message")
        return()
      }
      result <- tryCatch({
        shiny::withProgress(message = "Batch MS2 Processing", value = 0.15, {
          run_pending_ms2_processing(project()$root, active_mode(), parameters(), actor = "user")
        })
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
        NULL
      })
      if (!is.null(result)) {
        local_refresh(local_refresh() + 1L)
        if (is.function(refresh_project)) refresh_project()
        shiny::showNotification(
          paste0("Batch processing finished: processed ", result$processed, ", skipped ", result$skipped, " items",
                 if (result$failed) paste0(", failed ", result$failed, " items") else ""),
          type = if (result$failed) "warning" else "message",
          duration = 8
        )
      }
    })

    shiny::observeEvent(input$approve_all_processing, {
      rows <- units()
      pending <- if (!nrow(rows)) 0L else {
        completed <- !is.na(rows$processing_status) & rows$processing_status == "completed"
        waiting <- is.na(rows$processing_review_status) | rows$processing_review_status == "pending"
        sum(completed & waiting)
      }
      if (!pending) {
        shiny::showNotification("This mode has no finished units waiting for approval.", type = "message")
        return()
      }
      result <- tryCatch(
        approve_completed_ms2_processing(project()$root, active_mode(), input$processing_review_note, "user"),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          NULL
        }
      )
      if (!is.null(result)) {
        local_refresh(local_refresh() + 1L)
        if (is.function(refresh_project)) refresh_project()
        shiny::showNotification(
          paste0("Batch approval finished: approved ", result$approved, ", skipped ", result$skipped, " items",
                 if (result$failed) paste0(", failed ", result$failed, " items") else ""),
          type = if (result$failed) "warning" else "message",
          duration = 8
        )
      }
    })

    advance_ms2_unit <- function(current_id) {
      rows <- units()
      if (!nrow(rows)) return(invisible())
      waiting <- rows$candidate_match_id[
        !is.na(rows$processing_status) & rows$processing_status == "completed" &
          (is.na(rows$processing_review_status) | rows$processing_review_status == "pending") &
          rows$candidate_match_id != current_id
      ]
      if (length(waiting)) active_candidate_id(waiting[[1L]])
    }

    shiny::observeEvent(input$approve_processing, {
      row <- selected_unit()
      if (is.null(row) || is.na(row$ms2_processing_run_id[[1L]])) {
        shiny::showNotification("Select a finished processing result first.", type = "warning")
        return()
      }
      tryCatch({
        review_ms2_processing_run(project()$root, row$ms2_processing_run_id[[1L]], "approved", input$processing_review_note, "user")
        advance_ms2_unit(row$candidate_match_id[[1L]])
        local_refresh(local_refresh() + 1L)
        if (is.function(refresh_project)) refresh_project()
        shiny::showNotification("Approved and written to the Library.", type = "message")
      }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error"))
    })

    shiny::observeEvent(input$exclude_processing, {
      row <- selected_unit()
      if (is.null(row) || is.na(row$ms2_processing_run_id[[1L]])) {
        shiny::showNotification("Select a processing result first.", type = "warning")
        return()
      }
      tryCatch({
        review_ms2_processing_run(project()$root, row$ms2_processing_run_id[[1L]], "excluded", input$processing_review_note, "user")
        advance_ms2_unit(row$candidate_match_id[[1L]])
        local_refresh(local_refresh() + 1L)
        shiny::showNotification("This processing result is excluded and will not enter the library.", type = "warning")
      }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error"))
    })

    output$noise_rules <- DT::renderDT({
      snapshot <- project()
      shiny::req(snapshot)
      rules <- ms2_noise_rules(snapshot$root, active_mode())
      if (!nrow(rules)) return(DT::datatable(data.frame(Status = "This mode has no project-level electronic-noise m/z yet."), rownames = FALSE, options = list(dom = "t")))
      view <- data.frame(
        `Rule ID` = rules$noise_rule_id, Name = rules$rule_name,
        `Noise m/z` = rules$noise_mz, `Tolerance (Da)` = rules$tolerance_da,
        Enabled = ifelse(rules$enabled == 1L, "Yes", "No"), Note = rules$source_note,
        check.names = FALSE
      )
      DT::datatable(view, rownames = FALSE, class = "compact stripe", options = list(dom = "t", scrollX = TRUE))
    }, server = FALSE)

    shiny::observeEvent(list(active_mode(), local_refresh()), {
      snapshot <- project()
      shiny::req(snapshot)
      selected <- ms2_recommended_noise_selected(ms2_noise_rules(snapshot$root, active_mode()))
      session$sendInputMessage("recommended_noise_peaks", list(value = selected))
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$recommended_noise_peaks, {
      snapshot <- project()
      shiny::req(snapshot)
      incoming <- as.numeric(input$recommended_noise_peaks %||% character())
      current <- as.numeric(ms2_recommended_noise_selected(ms2_noise_rules(snapshot$root, active_mode())))
      if (identical(sort(incoming), sort(current))) return()
      tryCatch({
        sync_ms2_recommended_noise_rules(snapshot$root, active_mode(), selected_mz = incoming, actor = "user")
        local_refresh(local_refresh() + 1L)
      }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error"))
    }, ignoreInit = TRUE, ignoreNULL = FALSE)

    shiny::observeEvent(input$save_noise_rule, {
      tryCatch({
        save_ms2_noise_rule(
          project()$root, active_mode(), input$noise_rule_name,
          input$noise_rule_mz, input$noise_rule_tolerance,
          input$noise_rule_note, actor = "user"
        )
        local_refresh(local_refresh() + 1L)
        shiny::updateTextInput(session, "noise_rule_name", value = "")
        shiny::updateNumericInput(session, "noise_rule_mz", value = NA)
        shiny::updateTextInput(session, "noise_rule_note", value = "")
        shiny::showNotification("Electronic-noise rules saved.", type = "message")
      }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error"))
    })

    processing_result <- shiny::reactive({
      row <- selected_unit()
      if (is.null(row) || is.na(row$ms2_processing_run_id[[1L]]) || !nzchar(row$ms2_processing_run_id[[1L]])) return(NULL)
      ms2_processing_result(project()$root, row$ms2_processing_run_id[[1L]])
    })

    output$result_ui <- shiny::renderUI({
      row <- selected_unit()
      result <- processing_result()
      if (is.null(row)) return(NULL)
      if (is.null(result) || !nrow(result$spectra)) {
        return(shiny::div(class = "ms2-processing-empty-result", shiny::icon("wave-square"), 'No processing result yet. Set parameters, then click "Start / reprocess".'))
      }
      source_rows <- result$spectra[result$spectra$spectrum_type != "consensus" & !is.na(result$spectra$source_spectrum_id), , drop = FALSE]
      source_choices <- stats::setNames(source_rows$processed_spectrum_id, paste0(
        source_rows$source_spectrum_id, " · CE ", ifelse(is.na(source_rows$collision_energy), "—", source_rows$collision_energy),
        " · ", source_rows$retained_peak_count, "/", source_rows$raw_peak_count, " peaks"
      ))
      selected_output <- result$spectra[result$spectra$is_selected == 1L, , drop = FALSE]
      active_src_id <- shiny::isolate(input$processed_source)
      if (is.null(active_src_id) || !active_src_id %in% source_rows$processed_spectrum_id) {
        active_src_id <- if (nrow(source_rows)) source_rows$processed_spectrum_id[[1L]] else NULL
      }
      active_src_row <- if (!is.null(active_src_id)) {
        source_rows[source_rows$processed_spectrum_id == active_src_id, , drop = FALSE]
      } else data.frame()
      src_tic_txt <- if (nrow(active_src_row) && is.finite(active_src_row$retained_tic_proportion[[1L]])) {
        paste0(round(100 * active_src_row$retained_tic_proportion[[1L]], 1), "%")
      } else if (nrow(selected_output) && is.finite(selected_output$retained_tic_proportion[[1L]])) {
        paste0(round(100 * selected_output$retained_tic_proportion[[1L]], 1), "%")
      } else "—"
      src_peaks_txt <- if (nrow(active_src_row)) {
        raw_n <- active_src_row$raw_peak_count[[1L]] %||% 0L
        kept_n <- active_src_row$retained_peak_count[[1L]] %||% 0L
        paste0(kept_n, "/", raw_n, " kept (", max(0L, raw_n - kept_n), " removed)")
      } else "—"
      final_peaks_txt <- if (nrow(selected_output)) {
        paste0(selected_output$retained_peak_count[[1L]] %||% "—", " peaks")
      } else "—"
      scale_selected <- shiny::isolate(input$ms2_intensity_scale) %||% "sqrt"

      shiny::tagList(
        shiny::div(
          class = "ms2-result-summary",
          ms2_result_metric("Run", row$ms2_processing_run_id[[1L]]),
          ms2_result_metric("Output", paste0(row$output_type[[1L]] %||% "—", " · ", final_peaks_txt)),
          ms2_result_metric("Qualified", row$qualified_spectrum_count[[1L]] %||% 0),
          ms2_result_metric("Mean similarity", if (nrow(selected_output) && is.finite(selected_output$mean_similarity[[1L]])) round(selected_output$mean_similarity[[1L]], 3) else "—"),
          ms2_result_metric("Source peaks", src_peaks_txt),
          ms2_result_metric("Source retained TIC", src_tic_txt),
          if (length(source_choices)) shiny::div(class = "ms2-result-source", shiny::selectInput(ns("processed_source"), "Source member", choices = source_choices, selected = active_src_id))
        ),
        bslib::card(
          class = "ms2-mirror-spectrum-card",
          bslib::card_header(
            class = "ms2-mirror-header",
            shiny::div(
              class = "ms2-mirror-title-group",
              shiny::strong(paste0("Before · Raw Source MS2 ↔ Final output · ", row$output_type[[1L]] %||% "—")),
              shiny::span(class = "ms2-legend-chip kept", "● Kept source"),
              shiny::span(class = "ms2-legend-chip removed", "● Removed noise"),
              shiny::span(class = "ms2-legend-chip final", "● Final output")
            ),
            shiny::div(
              class = "ms2-scale-toggle",
              shiny::radioButtons(
                ns("ms2_intensity_scale"), NULL,
                choices = c("Square-root (√%)" = "sqrt", "Linear (%)" = "linear"),
                selected = scale_selected, inline = TRUE
              )
            )
          ),
          bslib::card_body(plotly::plotlyOutput(ns("mirror_ms2_plot"), height = "420px"))
        ),
        shiny::div(
          class = "ms2-library-review-actions",
          shiny::textInput(ns("processing_review_note"), "Review note", value = row$processing_review_note[[1L]] %||% "", placeholder = "Optional: note for spectrum selection or exclusion"),
          shiny::actionButton(ns("approve_processing"), "Approve and write to Library", icon = shiny::icon("circle-check"), class = "btn-success"),
          shiny::actionButton(ns("exclude_processing"), "Exclude this processing result", icon = shiny::icon("ban"), class = "btn-outline-danger")
        ),
        shiny::p(class = "text-muted ms2-processing-note", "Raw spectra and previous processing runs are never overwritten. This version implements electronic-noise removal, dynamic-noise filtering, RMassBank-explained-peak mass correction, similarity scoring, and representative/consensus output; MetFrag substructure annotation is left for a later version.")
      )
    })

    selected_source_peaks <- shiny::reactive({
      result <- processing_result()
      shiny::req(result)
      source_ids <- result$spectra$processed_spectrum_id[result$spectra$spectrum_type != "consensus" & !is.na(result$spectra$source_spectrum_id)]
      shiny::req(length(source_ids))
      selected <- input$processed_source %||% source_ids[[1L]]
      result$peaks[result$peaks$processed_spectrum_id == selected, , drop = FALSE]
    })

    output$mirror_ms2_plot <- plotly::renderPlotly({
      result <- processing_result()
      shiny::req(result)
      selected <- result$spectra$processed_spectrum_id[result$spectra$is_selected == 1L]
      shiny::req(length(selected))
      final_peaks <- result$peaks[result$peaks$processed_spectrum_id == selected[[1L]], , drop = FALSE]
      ms2_processing_mirror_plot(
        selected_source_peaks(),
        final_peaks,
        scale = input$ms2_intensity_scale %||% "sqrt"
      )
    })
  })
}

ms2_processing_empty_ui <- function(ns = NULL) {
  module_empty_project_ui(
    "wave-square",
    "Open a Project first",
    "MS2 Processing reads candidate peaks accepted in EIC Review together with their Source MS2.",
    ns = ns
  )
}

ms2_processing_workspace_ui <- function(ns, snapshot) {
  defaults <- ms2_processing_defaults()
  shiny::tagList(
    shiny::div(
      class = "page-heading ms2-processing-heading",
      shiny::div(shiny::h1("MS2 Processing"), shiny::p("Clean Source MS2 spectra and build a library-ready representative or consensus spectrum.")),
      shiny::div(class = "project-status active", shiny::icon("folder-open"), shiny::span(snapshot$project$name[[1L]]))
    ),
    bslib::card(class = "ms2-mode-card", bslib::card_body(shiny::div(class = "ms2-mode-toolbar", shiny::strong("Ion mode"), shiny::uiOutput(ns("mode_selector"))))),
    shiny::uiOutput(ns("summary_cards")),
    bslib::card(
      class = "ms2-parameters-card",
      bslib::card_header(shiny::strong("1. Processing Parameters & Batch Actions")),
      bslib::card_body(
        shiny::div(
          class = "ms2-processing-actions mb-2",
          shiny::actionButton(ns("run_pending_processing"), "Batch-process pending / failed units", icon = shiny::icon("forward"), class = "btn-success"),
          shiny::actionButton(ns("run_processing"), "Start / reprocess selected unit", icon = shiny::icon("play"), class = "btn-primary"),
          shiny::actionButton(ns("approve_all_processing"), "Batch-approve and write to Library", icon = shiny::icon("circle-check"), class = "btn-outline-success")
        ),
        shiny::tags$details(
          class = "review-advanced-details ms2-parameters-drawer",
          shiny::tags$summary("Configure denoising, mass-correction, consensus & electronic-noise parameters (defaults active)"),
          shiny::p(
            class = "ms2-parameter-help ms2-parameter-intro",
            "Each Source MS2 is cleaned with the four parameter groups below. Removing electronic-noise peaks, when enabled, runs before the other steps."
          ),
          shiny::div(
            class = "ms2-parameter-steps-grid",
            ms2_processing_step(
              "1", "Filter dynamic-noise peaks",
              "Remove peaks below the absolute intensity first, then remove dynamic noise from this spectrum's intensity structure.",
              ms2_parameter_field(
                shiny::numericInput(ns("dnf_threshold"), "DNF signal / noise threshold", defaults$dnf_threshold, min = 1, step = 0.1),
                "Find the signal onset from low intensity upward: a peak is signal when current peak / median of lower peaks ≥ this value; lower peaks are removed as dynamic noise."
              ),
              ms2_parameter_field(
                shiny::numericInput(ns("minimum_absolute_intensity"), "Minimum absolute intensity", defaults$minimum_absolute_intensity, min = 0, step = 100),
                "Peaks below this absolute intensity are removed first. 0 means no absolute-intensity filter."
              ),
              ms2_parameter_field(
                shiny::numericInput(ns("protected_top_peaks"), "Always protect top peaks", defaults$protected_top_peaks, min = 0, step = 1),
                "The N highest-intensity peaks are not removed as dynamic noise during DNF; the electronic-noise list can still remove them."
              )
            ),
            ms2_processing_step(
              "2", "Use explained fragments for mass correction",
              "Shift the whole spectrum's m/z by the mass error of explained fragments. No correction if fewer than 2 explained peaks.",
              ms2_parameter_field(
                shiny::checkboxInput(ns("mass_correction_enabled"), "Use explained fragments for mass correction", defaults$mass_correction_enabled),
                "When off, original m/z is kept with no shift."
              ),
              ms2_parameter_field(
                shiny::numericInput(ns("max_abs_mass_correction_ppm"), "Max correction (ppm)", defaults$max_abs_mass_correction_ppm, min = 0, step = 1),
                "Absolute cap for mass correction; larger shifts are truncated."
              )
            ),
            ms2_processing_step(
              "3", "Compute consensus spectrum",
              "Qualified spectra are merged into a consensus only when they are similar enough and share collision energy; otherwise one representative is kept.",
              ms2_parameter_field(
                shiny::numericInput(ns("similarity_threshold"), "Consensus similarity", defaults$similarity_threshold, min = 0, max = 1, step = 0.05),
                "Qualified spectra of the same candidate are merged into a consensus only when mean cosine similarity reaches this value and collision energies match."
              ),
              ms2_parameter_field(
                shiny::numericInput(ns("fragment_tolerance_da"), "Fragment tolerance (Da)", defaults$fragment_tolerance_da, min = 0.0001, step = 0.001),
                "m/z tolerance used when computing cosine similarity and merging consensus peaks."
              ),
              ms2_parameter_field(
                shiny::numericInput(ns("consensus_min_fraction"), "Consensus minimum fraction", defaults$consensus_min_fraction, min = 0, max = 1, step = 0.05),
                "A fragment is kept in the consensus only if it appears in at least this fraction of qualified spectra."
              )
            ),
            ms2_processing_step(
              "4", "Remove electronic-noise peaks",
              'Electronic Noise Rules. This step runs before dynamic-noise filtering. "Remove project electronic-noise peaks" is the master switch; when on, enabled noise m/z values for the current ion mode are removed. If the switch is off or the list is empty, no peaks are removed as electronic noise.',
              shiny::div(
                class = "ms2-step-wide",
                ms2_parameter_field(
                  shiny::checkboxInput(ns("electronic_noise_enabled"), "Remove project electronic-noise peaks", defaults$electronic_noise_enabled),
                  "Fragments matching the tolerance below are flagged and removed."
                ),
                shiny::div(
                  class = "ms2-recommended-noise",
                  shiny::tags$label(id = paste0(ns("recommended_noise_peaks"), "-label"), "Recommended electronic-noise peaks"),
                  ms2_recommended_noise_table_ui(ns, selected = character()),
                  shiny::p(class = "ms2-parameter-help", "Name and m/z only. None are selected by default; checking a peak enables it for the current ion mode. You can still add custom peaks below.")
                ),
                shiny::div(
                  class = "ms2-noise-form",
                  shiny::textInput(ns("noise_rule_name"), "Name", placeholder = "e.g. solvent background"),
                  shiny::numericInput(ns("noise_rule_mz"), "Noise m/z", value = NA, min = 0, step = 0.0001),
                  shiny::numericInput(ns("noise_rule_tolerance"), "Tolerance (Da)", value = 0.005, min = 0.0001, step = 0.001),
                  shiny::textInput(ns("noise_rule_note"), "Note", placeholder = "Optional")
                ),
                shiny::actionButton(ns("save_noise_rule"), "Save rules", icon = shiny::icon("plus"), class = "btn-outline-primary"),
                DT::dataTableOutput(ns("noise_rules"))
              )
            )
          ),
          bslib::accordion(
            open = FALSE,
            bslib::accordion_panel(
              "Spectrum QC",
              shiny::div(
                class = "ms2-parameter-grid",
                ms2_parameter_field(
                  shiny::numericInput(ns("minimum_retained_peaks"), "Minimum retained peaks", defaults$minimum_retained_peaks, min = 1, step = 1),
                  "If filtered peak count is below this value, the spectrum is marked excluded and omitted from the final output."
                ),
                ms2_parameter_field(
                  shiny::numericInput(ns("warning_retained_peaks"), "Warning below peaks", defaults$warning_retained_peaks, min = 1, step = 1),
                  "Below this peak count, but not below the minimum, the spectrum is marked warning and can still be used."
                )
              )
            )
          )
        )
      )
    ),
    bslib::card(
      class = "ms2-units-card",
      bslib::card_header(shiny::div(shiny::strong("2. Processing Units"), shiny::span(class = "text-muted", "Only candidate peaks accepted in EIC Review and carrying Source MS2 are listed."))),
      bslib::card_body(DT::dataTableOutput(ns("unit_table")))
    ),
    bslib::card(
      class = "ms2-result-card",
      bslib::card_header(shiny::strong("3. Processing Result")),
      bslib::card_body(shiny::uiOutput(ns("result_ui")))
    )
  )
}

ms2_processing_status_label <- function(status, qc_status = NA_character_, rt_ready = 1L) {
  if (!ms2_unit_is_rt_ready(rt_ready)) return("Finish RT Processing for this batch first")
  if (is.na(status) || !nzchar(status)) return("Pending")
  if (status == "completed" && identical(qc_status, "warning")) return("Completed · QC warning")
  c(queued = "Queued", running = "Processing", completed = "Completed", failed = "Processing failed")[[status]] %||% status
}

ms2_unit_is_rt_ready <- function(rt_ready) {
  if (!length(rt_ready)) return(FALSE)
  identical(as.integer(rt_ready)[[1L]], 1L)
}

ms2_units_rt_ready <- function(rt_ready) {
  ready <- as.integer(rt_ready)
  !is.na(ready) & ready == 1L
}

ms2_processable_pending_count <- function(rows) {
  if (is.null(rows) || !nrow(rows)) return(0L)
  pending <- is.na(rows$processing_status) | rows$processing_status == "failed"
  as.integer(sum(pending & ms2_units_rt_ready(rows$rt_ready), na.rm = TRUE))
}

ms2_result_metric <- function(label, value) {
  shiny::div(class = "ms2-result-metric", shiny::span(label), shiny::strong(value))
}

ms2_parameter_field <- function(input, help) {
  shiny::div(class = "ms2-parameter-field", input, shiny::p(class = "ms2-parameter-help", help))
}

ms2_recommended_noise_table_ui <- function(ns, selected = character()) {
  catalog <- ms2_recommended_electronic_noise_peaks()
  selected <- as.character(selected)
  n_cols <- 2L
  n_rows <- as.integer(ceiling(nrow(catalog) / n_cols))
  header <- shiny::tags$tr(
    shiny::tags$th(""),
    shiny::tags$th("Name"),
    shiny::tags$th("m/z"),
    shiny::tags$th(""),
    shiny::tags$th("Name"),
    shiny::tags$th("m/z")
  )
  body_rows <- lapply(seq_len(n_rows), function(row) {
    cells <- list()
    for (col in seq_len(n_cols)) {
      idx <- (col - 1L) * n_rows + row
      if (idx > nrow(catalog)) {
        cells <- c(cells, list(shiny::tags$td(), shiny::tags$td(), shiny::tags$td()))
      } else {
        mz <- as.character(catalog$noise_mz[[idx]])
        input_id <- paste0(ns("recommended_noise_peaks"), "-", idx)
        cells <- c(cells, list(
          shiny::tags$td(class = "ms2-recommended-noise-check", shiny::tags$input(
            id = input_id, type = "checkbox", name = ns("recommended_noise_peaks"),
            value = mz, checked = if (mz %in% selected) "checked" else NULL
          )),
          shiny::tags$td(shiny::tags$label(`for` = input_id, catalog$name[[idx]])),
          shiny::tags$td(class = "ms2-recommended-noise-mz", mz)
        ))
      }
    }
    shiny::tags$tr(cells)
  })
  shiny::div(
    id = ns("recommended_noise_peaks"),
    class = "form-group shiny-input-checkboxgroup shiny-input-container ms2-recommended-noise-input",
    role = "group",
    `aria-labelledby` = paste0(ns("recommended_noise_peaks"), "-label"),
    shiny::tags$table(
      class = "ms2-recommended-noise-table",
      shiny::tags$thead(header),
      shiny::tags$tbody(body_rows)
    )
  )
}

ms2_processing_step <- function(index, title, summary, ...) {
  shiny::div(
    class = "ms2-step",
    shiny::div(
      class = "ms2-step-heading",
      shiny::span(class = "ms2-step-index", index),
      shiny::strong(class = "ms2-step-title", title)
    ),
    shiny::p(class = "ms2-step-summary", summary),
    shiny::div(class = "ms2-parameter-grid", ...)
  )
}

ms2_processing_stick_plot <- function(peaks, view = c("raw", "filtered", "final")) {
  view <- match.arg(view)
  if (!nrow(peaks)) return(plotly::layout(plotly::plot_ly(), annotations = list(list(text = "Spectrum has no peaks", showarrow = FALSE))))
  mz_range <- range(peaks$raw_mz, finite = TRUE)
  if (view == "raw") {
    plot_data <- transform(peaks, mz = raw_mz, intensity = raw_intensity, state = ifelse(kept == 1L, "Retained", "Removed"))
  } else {
    plot_data <- peaks[peaks$kept == 1L, , drop = FALSE]
    plot_data <- transform(plot_data, mz = processed_mz, intensity = processed_intensity, state = "Retained")
  }
  if (!nrow(plot_data)) return(plotly::layout(plotly::plot_ly(), annotations = list(list(text = "No peaks retained after filtering", showarrow = FALSE))))
  maximum <- max(plot_data$intensity, na.rm = TRUE)
  plot_data$relative_intensity <- if (is.finite(maximum) && maximum > 0) 100 * plot_data$intensity / maximum else 0
  plot_data$formula_label <- ifelse(is.na(plot_data$fragment_formula), "", plot_data$fragment_formula)
  plot_data$hover <- paste0(
    "m/z ", format(round(plot_data$mz, 5), trim = TRUE), "<br>Relative intensity ", round(plot_data$relative_intensity, 1), "%",
    ifelse(nzchar(plot_data$formula_label), paste0("<br>Formula ", plot_data$formula_label), ""),
    ifelse(plot_data$state == "Removed", paste0("<br>Removed: ", plot_data$removal_reason), "")
  )
  labels <- plot_data[nzchar(plot_data$formula_label) & plot_data$state == "Retained", , drop = FALSE]
  if (nrow(labels)) {
    labels <- head(labels[order(labels$relative_intensity, decreasing = TRUE), , drop = FALSE], 12L)
    labels$label <- labels$formula_label
  } else {
    labels <- NULL
  }
  ms2_centroid_stick_plot(
    plot_data$mz, plot_data$intensity,
    color = ifelse(plot_data$state == "Removed", "#C7CDD4", "#176B87"),
    hover = plot_data$hover, labels = labels, mz_range = mz_range
  )
}

ms2_processing_mirror_plot <- function(before_peaks, final_peaks, scale = c("sqrt", "linear")) {
  scale <- match.arg(scale)
  empty <- function(text) plotly::layout(plotly::plot_ly(), annotations = list(list(text = text, showarrow = FALSE)))
  before_n <- if (is.null(before_peaks)) 0L else nrow(before_peaks)
  final_n <- if (is.null(final_peaks)) 0L else nrow(final_peaks)
  if (!before_n && !final_n) return(empty("Spectrum has no peaks"))
  mz_vals <- c(
    if (before_n) before_peaks$raw_mz else numeric(),
    if (final_n) final_peaks$raw_mz else numeric(),
    if (final_n) final_peaks$processed_mz else numeric()
  )
  mz_range <- range(mz_vals, finite = TRUE)
  if (!all(is.finite(mz_range))) mz_range <- c(0, 1)
  pad <- diff(mz_range)
  if (!is.finite(pad) || pad <= 0) pad <- 1
  mz_range <- mz_range + c(-0.02, 0.02) * pad

  scale_y <- function(rel_pct) {
    rel_pct <- pmax(0, rel_pct)
    if (identical(scale, "sqrt")) 10 * sqrt(rel_pct) else rel_pct
  }

  add_stick_group <- function(plot, mz, rel_pct, color, hover, sign, legend_name, width = 1.7) {
    keep <- is.finite(mz) & is.finite(rel_pct)
    mz <- mz[keep]
    rel_pct <- rel_pct[keep]
    if (!length(mz)) return(plot)
    if (!is.null(hover) && length(hover) == length(keep)) hover <- hover[keep]
    scaled <- scale_y(rel_pct)
    x <- as.numeric(rbind(mz, mz, NA_real_))
    y <- as.numeric(rbind(0, sign * scaled, NA_real_))
    group_hover <- if (is.null(hover)) NULL else as.character(rbind("", hover, NA_character_))
    plotly::add_trace(
      plot, x = x, y = y, type = "scatter", mode = "lines",
      line = list(color = color, width = width),
      hoverinfo = if (is.null(group_hover)) "x+y" else "text",
      text = group_hover, name = legend_name, showlegend = FALSE, inherit = FALSE
    )
  }

  plot <- plotly::plot_ly()
  removal_summary <- ""
  if (before_n) {
    max_raw <- max(before_peaks$raw_intensity, na.rm = TRUE)
    before_rel <- if (is.finite(max_raw) && max_raw > 0) 100 * before_peaks$raw_intensity / max_raw else before_peaks$raw_intensity * 0
    formula_label <- if ("fragment_formula" %in% names(before_peaks)) ifelse(is.na(before_peaks$fragment_formula), "", before_peaks$fragment_formula) else rep("", before_n)
    kept_flag <- if ("kept" %in% names(before_peaks)) before_peaks$kept == 1L else rep(TRUE, before_n)
    reasons <- if ("removal_reason" %in% names(before_peaks)) as.character(before_peaks$removal_reason) else rep(NA_character_, before_n)
    hover <- paste0(
      "<b>", ifelse(kept_flag, "Before (Kept)", "Before (Removed noise)"), "</b>",
      "<br>m/z: ", format(round(before_peaks$raw_mz, 5), trim = TRUE),
      "<br>Relative intensity: ", sprintf("%.3f%%", before_rel),
      ifelse(nzchar(formula_label), paste0("<br>Formula: ", formula_label), ""),
      ifelse(!kept_flag & !is.na(reasons) & nzchar(reasons), paste0("<br>Reason: ", reasons), "")
    )
    if (any(!kept_flag)) {
      plot <- add_stick_group(
        plot, before_peaks$raw_mz[!kept_flag], before_rel[!kept_flag],
        color = "#94A3B8", hover = hover[!kept_flag], sign = 1,
        legend_name = "Removed noise", width = 1.8
      )
      n_dnf <- sum(!kept_flag & reasons == "dynamic_noise", na.rm = TRUE)
      n_elec <- sum(!kept_flag & reasons == "electronic_noise", na.rm = TRUE)
      n_other <- sum(!kept_flag) - n_dnf - n_elec
      parts <- c(
        if (n_dnf > 0L) paste0(n_dnf, " dynamic noise") else NULL,
        if (n_elec > 0L) paste0(n_elec, " electronic noise") else NULL,
        if (n_other > 0L) paste0(n_other, " low-intensity") else NULL
      )
      removal_summary <- paste0("Kept ", sum(kept_flag), "/", before_n, " source peaks · Removed: ", paste(parts, collapse = ", "))
    } else {
      removal_summary <- paste0("Kept ", sum(kept_flag), "/", before_n, " source peaks (0 removed)")
    }
    if (any(kept_flag)) {
      plot <- add_stick_group(
        plot, before_peaks$raw_mz[kept_flag], before_rel[kept_flag],
        color = "#176B87", hover = hover[kept_flag], sign = 1,
        legend_name = "Kept source", width = 1.8
      )
    }
  }
  if (final_n) {
    kept <- if ("kept" %in% names(final_peaks)) final_peaks[final_peaks$kept == 1L, , drop = FALSE] else final_peaks
    if (nrow(kept)) {
      max_fin <- max(kept$processed_intensity, na.rm = TRUE)
      fin_rel <- if (is.finite(max_fin) && max_fin > 0) 100 * kept$processed_intensity / max_fin else kept$processed_intensity * 0
      formula_label <- if ("fragment_formula" %in% names(kept)) ifelse(is.na(kept$fragment_formula), "", kept$fragment_formula) else rep("", nrow(kept))
      hover <- paste0(
        "<b>Final output</b>",
        "<br>m/z: ", format(round(kept$processed_mz, 5), trim = TRUE),
        "<br>Relative intensity: ", sprintf("%.3f%%", fin_rel),
        ifelse(nzchar(formula_label), paste0("<br>Formula: ", formula_label), "")
      )
      plot <- add_stick_group(
        plot, kept$processed_mz, fin_rel,
        color = "#C44536", hover = hover, sign = -1,
        legend_name = "Final", width = 1.8
      )
    }
  }
  plot <- plotly::add_trace(
    plot, x = mz_range, y = c(0, 0), type = "scatter", mode = "lines",
    line = list(color = "#94a3b8", width = 1), hoverinfo = "skip", showlegend = FALSE, inherit = FALSE
  )
  y_ticks <- if (identical(scale, "sqrt")) {
    list(
      vals = c(-100, -50, -20, 0, 20, 50, 100),
      text = c("100", "25", "4", "0", "4", "25", "100"),
      title = "Relative intensity (%, √-scaled)"
    )
  } else {
    list(
      vals = c(-100, -50, 0, 50, 100),
      text = c("100", "50", "0", "50", "100"),
      title = "Relative intensity (%)"
    )
  }
  ann_list <- list(
    list(x = 0.01, xref = "paper", y = 94, yref = "y", text = "Before (Source MS2)", showarrow = FALSE, xanchor = "left", font = list(size = 12, color = "#176B87")),
    list(x = 0.01, xref = "paper", y = -94, yref = "y", text = paste0("Final (", if (final_n) sum(if ("kept" %in% names(final_peaks)) final_peaks$kept == 1L else TRUE) else 0L, " peaks)"), showarrow = FALSE, xanchor = "left", font = list(size = 12, color = "#C44536"))
  )
  if (nzchar(removal_summary)) {
    ann_list[[length(ann_list) + 1L]] <- list(
      x = 0.99, xref = "paper", y = 94, yref = "y",
      text = removal_summary, showarrow = FALSE, xanchor = "right",
      font = list(size = 11, color = "#475569")
    )
  }
  plotly::layout(
    plot,
    xaxis = list(title = "Fragment m/z", range = mz_range, zeroline = FALSE),
    yaxis = list(
      title = y_ticks$title, range = c(-108, 108), zeroline = FALSE,
      tickvals = y_ticks$vals, ticktext = y_ticks$text
    ),
    annotations = ann_list,
    margin = list(l = 65, r = 15, t = 20, b = 50)
  )
}
