mod_eic_review_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "eic-review-page", shiny::uiOutput(ns("page")))
}

mod_eic_review_server <- function(id, current_project, refresh_project = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    local_refresh <- shiny::reactiveVal(0L)
    last_project_root <- shiny::reactiveVal(NULL)
    selected_compound_id <- shiny::reactiveVal(NULL)
    table_state <- shiny::reactiveVal(list(start = 0L, selected_id = NULL, search = "", columns = NULL))
    registered_ms2_ids <- shiny::reactiveVal(character())
    eic_cache <- new.env(parent = emptyenv())
    ms2_cache <- new.env(parent = emptyenv())

    project <- shiny::reactive({
      local_refresh()
      value <- current_project()
      if (is.null(value)) NULL else project_snapshot(value$root)
    })

    cached_ms2_spectra <- function(candidate_id) {
      key <- paste(project()$root, candidate_id, sep = "::")
      if (!exists(key, envir = ms2_cache, inherits = FALSE)) {
        assign(key, eic_review_ms2_spectra(project()$root, candidate_id), envir = ms2_cache)
      }
      get(key, envir = ms2_cache, inherits = FALSE)
    }

    shiny::observeEvent(current_project(), {
      value <- current_project()
      root <- if (is.null(value)) NULL else value$root
      previous <- last_project_root()
      eic_review_reset_session_caches(eic_cache, ms2_cache, previous, root)
      if (identical(root, previous)) return()
      last_project_root(root)
      selected_compound_id(NULL)
      registered_ms2_ids(character())
      table_state(list(start = 0L, selected_id = NULL, search = "", columns = NULL, status_filter = "all"))
      local_refresh(local_refresh() + 1L)
    }, ignoreInit = FALSE)

    shiny::observeEvent(input$go_projects, {
      bslib::nav_select("main_navigation", "Projects", session = session$rootScope())
    })
    shiny::observeEvent(input$open_rt_processing, {
      bslib::nav_select("main_navigation", "RT Processing", session = session$rootScope())
    })

    output$page <- shiny::renderUI({
      value <- current_project()
      if (is.null(value)) return(eic_review_empty_ui(ns))
      eic_review_workspace_ui(ns, project_snapshot(value$root))
    })

    workspace <- shiny::reactive({
      snapshot <- project()
      shiny::req(snapshot)
      eic_review_workspace_combined(snapshot$root, snapshot$ion_modes)
    })

    output$summary_cards <- shiny::renderUI({
      summary <- workspace()$summary
      all_done <- summary$compounds > 0L && summary$needs_review == 0L
      shiny::tagList(
        if (all_done) shiny::div(
          class = "validation-routing-banner ready mb-3",
          shiny::div(
            shiny::icon("circle-check"),
            shiny::div(
              shiny::strong(paste0("All ", summary$compounds, " metabolites reviewed")),
              shiny::p(paste0(summary$ready_for_ms2, " accepted candidates with MS2 are ready. Proceed to RT Processing next."))
            )
          ),
          shiny::div(
            class = "validation-routing-actions",
            shiny::actionButton(ns("open_rt_processing"), "Continue to RT Processing", class = "btn-success btn-sm", icon = shiny::icon("arrow-right"))
          )
        ) else NULL,
        shiny::div(
          class = "eic-summary-grid",
          raw_summary_card("Metabolite", summary$compounds, "flask"),
          raw_summary_card("Review finished", summary$reviewed, "circle-check", "success"),
          raw_summary_card("In review", summary$needs_review, "clipboard-question", if (summary$needs_review) "warning" else NULL),
          raw_summary_card("No candidate peaks", summary$no_candidate, "circle-xmark", if (summary$no_candidate) "warning" else NULL),
          raw_summary_card("Multiple candidates", summary$multiple_candidates, "code-branch"),
          raw_summary_card("Ready for MS2 processing", summary$ready_for_ms2, "wave-square", "success")
        )
      )
    })

    shiny::observe({
      snap <- workspace()
      if (is.null(snap)) return()
      comps <- snap$compounds
      n_pending <- nrow(eic_filter_compounds(comps, "pending"))
      n_reviewed <- nrow(eic_filter_compounds(comps, "reviewed"))
      n_all <- nrow(comps)
      choices <- stats::setNames(
        c("pending", "reviewed", "all"),
        c(
          paste0("Pending (", n_pending, ")"),
          paste0("Reviewed (", n_reviewed, ")"),
          paste0("All (", n_all, ")")
        )
      )
      shiny::updateRadioButtons(
        session, "compound_status_filter",
        choices = choices,
        selected = shiny::isolate(input$compound_status_filter %||% "pending"),
        inline = TRUE
      )
    })

    visible_compounds <- shiny::reactive({
      snapshot <- workspace()
      shiny::req(snapshot)
      eic_filter_compounds(snapshot$compounds, input$compound_status_filter %||% "pending")
    })

    compound_table_data <- shiny::reactive({
      compounds <- visible_compounds()
      if (!nrow(compounds)) {
        message <- if (nrow(workspace()$compounds)) {
          "No metabolites under the current filter."
        } else {
          "This project has no metabolites with finished peak detection and sample mapping."
        }
        return(data.frame(Status = message))
      }
      data.frame(
        Status = vapply(compounds$review_status, eic_review_status_label, character(1L)),
        `Compound ID` = compounds$compound_id,
        `Uploaded name` = coalesce_uploaded_name(compounds$uploaded_name, compounds$preferred_name),
        `Confirmed name` = compounds$preferred_name,
        Modes = compounds$ion_modes,
        `ESI+ targets` = compounds$positive_targets,
        `ESI- targets` = compounds$negative_targets,
        `ESI+ candidates` = compounds$positive_candidates,
        `ESI- candidates` = compounds$negative_candidates,
        `With MS2` = compounds$candidates_with_ms2,
        Accepted = compounds$accepted_count,
        check.names = FALSE
      )
    })

    output$compound_table <- DT::renderDT({
      view <- compound_table_data()
      if (identical(names(view), "Status")) return(DT::datatable(view, rownames = FALSE, options = list(dom = "t")))
      saved <- table_state()
      restored <- eic_restore_table_state(
        visible_compounds(),
        saved_start = saved$start %||% 0L,
        saved_id = saved$selected_id,
        page_length = 12L,
        saved_search = saved$search,
        saved_columns = saved$columns
      )
      search_cols <- eic_dt_search_cols(restored$columns)
      DT::datatable(
        view, rownames = FALSE,
        selection = list(mode = "single", selected = restored$selected %||% 1L),
        filter = "top",
        class = "compact stripe hover",
        options = list(
          pageLength = 12, scrollX = TRUE, order = list(list(2, "asc")),
          stateSave = TRUE, displayStart = restored$start,
          search = list(search = restored$search %||% ""),
          searchCols = search_cols
        )
      )
    }, server = FALSE)

    shiny::observeEvent(input$compound_table_rows_selected, {
      compounds <- visible_compounds()
      selected <- input$compound_table_rows_selected %||% integer()
      if (nrow(compounds) && length(selected) && selected[[1L]] <= nrow(compounds)) {
        selected_compound_id(compounds$compound_id[[selected[[1L]]]])
      }
    }, ignoreInit = TRUE)

    selected_compound <- shiny::reactive({
      compounds <- workspace()$compounds
      if (!nrow(compounds)) return(NULL)
      compound_id <- selected_compound_id()
      if (!is.null(compound_id) && compound_id %in% compounds$compound_id) {
        return(compounds[compounds$compound_id == compound_id, , drop = FALSE])
      }
      selected <- input$compound_table_rows_selected %||% integer()
      if (length(selected) && selected[[1L]] <= nrow(compounds)) return(compounds[selected[[1L]], , drop = FALSE])
      NULL
    })

    candidates <- shiny::reactive({
      compound <- selected_compound()
      if (is.null(compound)) return(data.frame())
      eic_review_compound_candidates(project()$root, compound$compound_id[[1L]])
    })

    evaluated_candidates <- shiny::reactive({
      rows <- candidates()
      if (!nrow(rows)) return(rows)
      evaluated <- eic_review_candidate_recommendations(project()$root, rows, cache_only = TRUE)
      annotations <- attr(evaluated, "primary_annotations") %||% list()
      if (length(annotations)) {
        for (candidate_id in names(annotations)) {
          row <- evaluated[evaluated$candidate_match_id == candidate_id, , drop = FALSE]
          if (!nrow(row) || is.na(row$recommendation_spectrum_id[[1L]])) next
          key <- paste(project()$root, candidate_id, row$recommendation_spectrum_id[[1L]], sep = "::")
          assign(key, annotations[[candidate_id]][[1L]], envir = ms2_cache)
        }
      }
      evaluated
    })

    visible_candidates <- shiny::reactive({
      eic_visible_adduct_rows(evaluated_candidates(), isTRUE(input$show_other_adducts))
    })

    output$compound_context <- shiny::renderUI({
      compound <- selected_compound()
      if (is.null(compound)) return(shiny::div(class = "raw-detail-empty", "Select a metabolite in the table above first."))
      shiny::div(
        class = "eic-compound-context",
        shiny::div(shiny::span("Uploaded name"), shiny::strong(coalesce_uploaded_name(compound$uploaded_name[[1L]], compound$preferred_name[[1L]]))),
        shiny::div(shiny::span("Confirmed name"), shiny::strong(paste0(compound$preferred_name[[1L]], " · ", compound$compound_id[[1L]]))),
        shiny::div(shiny::span("Ion modes"), shiny::strong(compound$ion_modes[[1L]])),
        shiny::div(shiny::span("Ion Targets"), shiny::strong(compound$ion_target_count[[1L]])),
        shiny::div(shiny::span("Candidates"), shiny::strong(compound$candidate_count[[1L]])),
        shiny::div(shiny::span("With MS2"), shiny::strong(compound$candidates_with_ms2[[1L]])),
        shiny::div(shiny::span("Review status"), shiny::strong(eic_review_status_label(compound$review_status[[1L]])))
      )
    })

    plot_key <- shiny::reactiveVal(NULL)
    eic_plot_store <- new.env(parent = emptyenv())

    shiny::observe({
      value <- current_project()
      compound <- if (is.null(value)) NULL else selected_compound()
      if (is.null(compound)) {
        plot_key(NULL)
        return()
      }
      root <- value$root
      cid <- compound$compound_id[[1L]]
      show_other <- isTRUE(input$show_other_adducts)
      rows <- eic_review_compound_candidates(root, cid)
      traces <- list()
      for (mode in c("positive", "negative")) {
        primary_key <- paste(root, cid, mode, "full-gradient", sep = "::")
        if (!exists(primary_key, envir = eic_cache, inherits = FALSE)) {
          trace <- tryCatch(
            extract_compound_full_gradient_eic(root, cid, mode, adducts = eic_primary_adducts()),
            error = function(e) structure(data.frame(), extraction_error = conditionMessage(e))
          )
          assign(primary_key, trace, envir = eic_cache)
        }
        primary_trace <- get(primary_key, envir = eic_cache, inherits = FALSE)
        if (show_other) {
          extra_key <- paste(root, cid, mode, "full-gradient-other", sep = "::")
          if (!exists(extra_key, envir = eic_cache, inherits = FALSE)) {
            contexts <- tryCatch(
              eic_review_compound_trace_context(root, cid, mode),
              error = function(e) data.frame()
            )
            other_adducts <- if (nrow(contexts)) setdiff(unique(contexts$adduct), eic_primary_adducts()) else character()
            extra <- tryCatch(
              extract_compound_full_gradient_eic(root, cid, mode, adducts = other_adducts),
              error = function(e) structure(data.frame(), extraction_error = conditionMessage(e))
            )
            assign(extra_key, extra, envir = eic_cache)
          }
          extra_trace <- get(extra_key, envir = eic_cache, inherits = FALSE)
          traces[[mode]] <- eic_combine_adduct_traces(primary_trace, extra_trace)
        } else {
          traces[[mode]] <- primary_trace
        }
      }
      store_key <- paste(root, cid, sep = "::")
      plot_id <- paste(store_key, if (show_other) "all" else "primary", sep = "::")
      entry <- list(rows = rows, traces = traces)
      eic_plot_store[[store_key]] <- entry
      eic_plot_store[[plot_id]] <- entry
      plot_key(plot_id)
    })

    output$positive_eic <- plotly::renderPlotly({
      key <- plot_key()
      if (is.null(key)) return(plotly::plot_ly())
      entry <- eic_plot_store[[key]]
      rows <- eic_visible_adduct_rows(entry$rows, isTRUE(input$show_other_adducts))
      keep <- if ("ion_mode" %in% names(rows)) rows$ion_mode == "positive" else logical()
      eic_full_gradient_plot(entry$traces$positive, rows[keep, , drop = FALSE], "positive")
    })

    output$negative_eic <- plotly::renderPlotly({
      key <- plot_key()
      if (is.null(key)) return(plotly::plot_ly())
      entry <- eic_plot_store[[key]]
      rows <- eic_visible_adduct_rows(entry$rows, isTRUE(input$show_other_adducts))
      keep <- if ("ion_mode" %in% names(rows)) rows$ion_mode == "negative" else logical()
      eic_full_gradient_plot(entry$traces$negative, rows[keep, , drop = FALSE], "negative")
    })

    collect_candidate_decisions <- function(rows) {
      if (!nrow(rows)) {
        return(eic_collect_candidate_decisions(character(), character(), character()))
      }
      decisions <- vapply(
        rows$candidate_match_id,
        function(id) input[[paste0("decision_", id)]] %||% "undecided",
        character(1L)
      )
      reasons <- vapply(
        rows$candidate_match_id,
        function(id) input[[paste0("reason_", id)]] %||% "",
        character(1L)
      )
      eic_collect_candidate_decisions(rows$candidate_match_id, decisions, reasons)
    }

    output$candidate_toolbar <- shiny::renderUI({
      compound <- selected_compound()
      if (is.null(compound)) return(NULL)
      rows <- visible_candidates()
      all_rows <- evaluated_candidates()
      if (!nrow(all_rows)) {
        return(shiny::div(
          class = "eic-review-toolbar",
          shiny::textInput(ns("compound_review_note"), NULL, placeholder = "Note (optional)", width = "240px"),
          shiny::actionButton(ns("mark_compound_not_detected"), "Mark as not detected", icon = shiny::icon("circle-xmark"), class = "btn-outline-warning"),
          shiny::actionButton(ns("mark_compound_not_measured"), "Mark as not measured", icon = shiny::icon("ban"), class = "btn-outline-secondary")
        ))
      }
      shiny::div(
        class = "eic-review-toolbar eic-review-toolbar-clean",
        shiny::div(
          class = "eic-primary-actions",
          if (nrow(rows) && any(rows$recommended)) {
            shiny::actionButton(ns("accept_recommended"), "Accept recommended & finish", icon = shiny::icon("star"), class = "btn-success")
          } else NULL,
          shiny::actionButton(ns("finish_compound_review"), "Save & finish this compound", icon = shiny::icon("check-double"), class = "btn-primary")
        ),
        shiny::tags$details(
          class = "eic-batch-more-actions",
          shiny::tags$summary("More batch actions"),
          shiny::div(
            class = "eic-secondary-actions",
            if (nrow(rows)) shiny::actionButton(ns("save_candidate_reviews"), "Save draft without finishing", icon = shiny::icon("floppy-disk"), class = "btn-outline-primary btn-sm"),
            if (nrow(rows)) shiny::actionButton(ns("accept_all"), "Accept all", icon = shiny::icon("check-double"), class = "btn-outline-success btn-sm"),
            if (nrow(rows)) shiny::selectInput(ns("bulk_reject_reason"), NULL, choices = c("Rejection reason" = "", eic_review_rejection_reasons()), width = "190px"),
            if (nrow(rows)) shiny::actionButton(ns("reject_all"), "Reject all", icon = shiny::icon("xmark"), class = "btn-outline-danger btn-sm")
          )
        ),
        shiny::div(class = "eic-review-toolbar-note", 'Unselected candidates in both ESI+ and ESI- are automatically marked "not selected" when you finish a compound.')
      )
    })

    output$candidate_cards <- shiny::renderUI({
      rows <- visible_candidates()
      if (!nrow(rows)) {
        if (nrow(evaluated_candidates()) && !isTRUE(input$show_other_adducts)) {
          return(shiny::div(class = "raw-detail-empty", 'Only primary adducts are shown. Turn on "Show other adducts" to see the rest.'))
        }
        return(NULL)
      }
      shiny::div(class = "eic-ms2-comparison-grid", lapply(seq_len(nrow(rows)), function(i) {
        row <- rows[i, , drop = FALSE]
        token <- row$candidate_match_id[[1L]]
        spectra <- cached_ms2_spectra(token)
        spectrum_choices <- if (nrow(spectra)) {
          stats::setNames(spectra$source_spectrum_id, paste0(
            ifelse(spectra$is_primary == 1L, "Primary (highest TIC) ·", ""), spectra$source_spectrum_id,
            " · RT ", round(spectra$retention_time_min, 3), " · CE ", ifelse(is.na(spectra$collision_energy), "—", spectra$collision_energy)
          ))
        } else character()
        bslib::card(
          class = paste("eic-ms2-candidate-card", row$decision[[1L]]),
          bslib::card_header(
            shiny::div(
              class = "eic-candidate-header",
              shiny::div(
                shiny::strong(paste0(row$candidate_label[[1L]], " · ", if (row$ion_mode[[1L]] == "positive") "ESI+" else "ESI-", " · ", row$adduct[[1L]])),
                shiny::span(paste0(row$sample_name[[1L]], " · RT ", round(row$apex_rt_min[[1L]], 3), " min · ", round(row$mass_error_ppm[[1L]], 2), " ppm"))
              ),
              if (isTRUE(row$recommended[[1L]])) shiny::span(class = "eic-recommended-badge", shiny::icon("star"), paste0("Recommended · ", row$recommendation_score[[1L]]))
            )
          ),
          bslib::card_body(
            shiny::div(
              class = "eic-ms2-heading",
              shiny::h5("Source MS2"),
              if (length(spectrum_choices)) shiny::selectInput(ns(paste0("ms2_select_", token)), NULL, choices = spectrum_choices) else
                shiny::div(class = "raw-detail-empty", "This candidate peak has no linked Source MS2.")
            ),
            if (length(spectrum_choices)) plotly::plotlyOutput(ns(paste0("ms2_plot_", token)), height = "285px"),
            shiny::uiOutput(ns(paste0("ms2_annotation_", token))),
            shiny::div(
              class = paste("eic-recommendation-summary", if (isTRUE(row$recommended[[1L]])) "recommended" else "not-recommended"),
              if (isTRUE(row$recommended[[1L]])) shiny::icon("star") else shiny::icon("circle-info"),
              if (isTRUE(row$recommended[[1L]])) row$recommendation_reason[[1L]] else paste0("Not recommended:", row$recommendation_reason[[1L]])
            ),
            shiny::div(
              class = "eic-candidate-decision",
              shiny::radioButtons(ns(paste0("decision_", token)), "Decision",
                                  choices = eic_candidate_decision_choices(),
                                  selected = row$decision[[1L]], inline = TRUE),
              if (identical(row$decision[[1L]], "rejected") && identical(row$rejection_reason[[1L]], "not_selected")) {
                shiny::span(class = "eic-not-selected-badge", "Not selected (automatic)")
              },
              shiny::conditionalPanel(
                condition = sprintf("input['%s'] === 'rejected'", ns(paste0("decision_", token))),
                shiny::selectInput(
                  ns(paste0("reason_", token)), "Reject reason *",
                  choices = c("Please select" = "", eic_review_rejection_reasons()),
                  selected = row$rejection_reason[[1L]] %||% ""
                ),
                shiny::textInput(ns(paste0("note_", token)), "Note (optional)", value = row$review_note[[1L]] %||% "", placeholder = "Optional")
              )
            )
          )
        )
      }))
    })

    output$ms2_review_section <- shiny::renderUI({
      rows <- evaluated_candidates()
      if (!nrow(rows)) return(NULL)
      bslib::card(
        class = "eic-ms2-review-card",
        bslib::card_header(
          shiny::div(
            shiny::strong("3. Candidate MS2 Comparison"),
            shiny::span("Only candidates with Source MS2 are shown; numbering matches the EIC plots.")
          )
        ),
        bslib::card_body(
          shinycssloaders::withSpinner(shiny::uiOutput(ns("candidate_cards")), type = 4, color = "#176B87", proxy.height = "220px")
        )
      )
    })

    shiny::observe({
      rows <- evaluated_candidates()
      current_ids <- if (!nrow(rows)) character() else as.character(rows$candidate_match_id)
      stale <- eic_stale_output_ids(registered_ms2_ids(), current_ids)
      for (id in stale) {
        output[[paste0("ms2_plot_", id)]] <- NULL
        output[[paste0("ms2_annotation_", id)]] <- NULL
      }
      registered_ms2_ids(current_ids)
      if (!length(current_ids)) return()
      lapply(current_ids, function(candidate_id) {
        local({
          id <- candidate_id
          output[[paste0("ms2_plot_", id)]] <- plotly::renderPlotly({
            spectra <- cached_ms2_spectra(id)
            shiny::req(nrow(spectra))
            spectrum_id <- input[[paste0("ms2_select_", id)]] %||% spectra$source_spectrum_id[[1L]]
            key <- paste(project()$root, id, spectrum_id, sep = "::")
            if (!exists(key, envir = ms2_cache, inherits = FALSE)) {
              assign(key, annotate_source_ms2_rmassbank(project()$root, id, spectrum_id), envir = ms2_cache)
            }
            annotation <- get(key, envir = ms2_cache, inherits = FALSE)
            ms2_stick_plot(annotation$peaks, spectrum_id)
          })
          output[[paste0("ms2_annotation_", id)]] <- shiny::renderUI({
            spectra <- cached_ms2_spectra(id)
            if (!nrow(spectra)) return(NULL)
            spectrum_id <- input[[paste0("ms2_select_", id)]] %||% spectra$source_spectrum_id[[1L]]
            key <- paste(project()$root, id, spectrum_id, sep = "::")
            if (!exists(key, envir = ms2_cache, inherits = FALSE)) {
              assign(key, annotate_source_ms2_rmassbank(project()$root, id, spectrum_id), envir = ms2_cache)
            }
            annotation <- get(key, envir = ms2_cache, inherits = FALSE)
            if (!identical(annotation$status, "completed")) {
              return(shiny::div(class = "eic-fragment-summary warning", shiny::icon("triangle-exclamation"), annotation$message))
            }
            summary <- annotation$summary
            shiny::div(
              class = "eic-fragment-summary",
              shiny::strong(paste0("RMassBank fragment formula pre-annotation: ", summary$explained_peaks, "/", summary$total_peaks, " peaks")),
              shiny::span(paste0("Peak explanation ", round(summary$peak_coverage, 1), "% · intensity explanation ", round(summary$intensity_coverage, 1), "%")),
              shiny::tags$small("Used to compare MS2 evidence across candidates and ion modes; noise filtering, mass correction, and consensus merging run in the next module.")
            )
          })
        })
      })
    })

    refresh_after_review <- function(message, advance = FALSE) {
      start <- 0L
      search <- ""
      columns <- NULL
      state <- input$compound_table_state
      if (is.list(state)) {
        if (!is.null(state$start)) start <- as.integer(state$start)[[1L]]
        if (is.list(state$search) && !is.null(state$search$search)) {
          search <- as.character(state$search$search)[[1L]]
        } else if (!is.null(state$search) && !is.list(state$search)) {
          search <- as.character(state$search)[[1L]]
        }
        if (!is.null(state$columns)) columns <- eic_dt_search_cols(state$columns)
      }
      next_id <- selected_compound_id()
      if (isTRUE(advance)) {
        before <- tryCatch(visible_compounds(), error = function(e) data.frame())
        next_id <- eic_next_visible_compound_id(before, selected_compound_id())
        selected_compound_id(next_id)
      }
      table_state(list(
        start = start, selected_id = next_id,
        search = search, columns = columns
      ))
      local_refresh(local_refresh() + 1L)
      shiny::showNotification(message, type = "message", duration = 7)
    }

    shiny::observeEvent(input$save_candidate_reviews, {
      rows <- visible_candidates()
      if (!nrow(rows)) return()
      result <- tryCatch({
        for (candidate_id in rows$candidate_match_id) {
          decision <- input[[paste0("decision_", candidate_id)]] %||% "undecided"
          reason <- input[[paste0("reason_", candidate_id)]] %||% ""
          note <- input[[paste0("note_", candidate_id)]] %||% ""
          save_eic_candidate_reviews(project()$root, candidate_id, decision,
                                     rejection_reason = if (nzchar(reason)) reason else NULL,
                                     note = note, actor = "user")
        }
        TRUE
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error", duration = 9)
        FALSE
      })
      if (result) refresh_after_review("Saved per-candidate review decisions for this compound in both ion modes.")
    })

    shiny::observeEvent(input$finish_compound_review, {
      compound <- selected_compound()
      shiny::req(compound)
      rows <- visible_candidates()
      current_accepted <- if (nrow(rows)) {
        sum(vapply(rows$candidate_match_id, function(id) {
          input[[paste0("decision_", id)]] %||% "undecided" %in% c("accepted", "accepted_ms2_only")
        }, logical(1L)))
      } else 0L
      current_undecided <- if (nrow(evaluated_candidates())) {
        sum(vapply(evaluated_candidates()$candidate_match_id, function(id) {
          identical(input[[paste0("decision_", id)]] %||% "undecided", "undecided")
        }, logical(1L)))
      } else 0L
      shiny::showModal(shiny::modalDialog(
        shiny::h4(paste0("Finish ", compound$preferred_name[[1L]], "'s cross-mode review?")),
        shiny::p('After confirm, unselected candidate peaks in positive and negative mode are marked "not selected (not committed this time)"; accepted or explicitly rejected decisions are kept.'),
        shiny::tags$ul(
          shiny::tags$li(paste0("Ion Targets: ", compound$ion_target_count[[1L]])),
          shiny::tags$li(paste0("Positive candidates:", compound$positive_candidates[[1L]])),
          shiny::tags$li(paste0("Negative candidates:", compound$negative_candidates[[1L]])),
          shiny::tags$li(paste0("Current selection accepts:", current_accepted)),
          shiny::tags$li(paste0("Still undecided:", current_undecided))
        ),
        footer = shiny::tagList(
          shiny::modalButton("Return to continue review"),
          shiny::actionButton(ns("confirm_finish_compound_review"), "Confirm review complete", class = "btn-primary", icon = shiny::icon("check-double"))
        )
      ))
    })

    shiny::observeEvent(input$confirm_finish_compound_review, {
      shiny::removeModal()
      compound <- selected_compound()
      shiny::req(compound)
      result <- tryCatch({
        rows <- visible_candidates()
        decisions <- collect_candidate_decisions(rows)
        if (nrow(rows)) {
          for (ion_target_id in unique(rows$ion_target_id)) {
            target_rows <- rows[rows$ion_target_id == ion_target_id, , drop = FALSE]
            target_ids <- target_rows$candidate_match_id
            accepted_ids <- intersect(decisions$accepted_ids, target_ids)
            ms2_only_ids <- intersect(decisions$ms2_only_ids, target_ids)
            explicit_rejections <- decisions$explicit_rejections[names(decisions$explicit_rejections) %in% target_ids]
            finish_eic_target_review(
              project()$root, ion_target_id, accepted_ids = accepted_ids,
              ms2_only_ids = ms2_only_ids, explicit_rejections = explicit_rejections,
              actor = "user", require_ms2 = TRUE
            )
          }
        }
        finish_eic_compound_review_all_modes(project()$root, compound$compound_id[[1L]], actor = "user")
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "warning", duration = 8)
        NULL
      })
      if (!is.null(result)) {
        refresh_after_review(
          paste0("Completed ", compound$preferred_name[[1L]], "'s joint positive/negative review."),
          advance = TRUE
        )
      }
    })

    shiny::observeEvent(input$accept_all, {
      rows <- visible_candidates()
      if (!nrow(rows)) return()
      save_eic_candidate_reviews(project()$root, rows$candidate_match_id, "accepted", actor = "user")
      refresh_after_review(paste0("Accepted ", nrow(rows), " candidate peaks."))
    })

    shiny::observeEvent(input$accept_recommended, {
      compound <- selected_compound()
      rows <- visible_candidates()
      if (!nrow(rows)) return()
      result <- tryCatch({
        rec <- accept_recommended_eic_candidates(project()$root, rows, actor = "user")
        if (!is.null(compound)) {
          finish_eic_compound_review_all_modes(project()$root, compound$compound_id[[1L]], actor = "user")
        }
        rec
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "warning", duration = 8)
        NULL
      })
      if (is.null(result)) return()
      refresh_after_review(
        paste0(
          "Accepted ", result$accepted, " recommended ",
          ifelse(result$accepted == 1L, "candidate", "candidates"),
          if (result$rejected) paste0(" (marked ", result$rejected, " remaining as not selected)") else "",
          " and finished this compound."
        ),
        advance = TRUE
      )
    })

    shiny::observeEvent(input$reject_all, {
      rows <- visible_candidates()
      if (!nrow(rows)) return()
      reason <- input$bulk_reject_reason %||% ""
      if (!nzchar(reason)) {
        shiny::showNotification("Choose a rejection reason first.", type = "warning")
        return()
      }
      save_eic_candidate_reviews(project()$root, rows$candidate_match_id, "rejected", rejection_reason = reason, actor = "user")
      refresh_after_review(paste0("Rejected ", nrow(rows), " candidate peaks."))
    })

    save_compound_target_status <- function(status, message) {
      compound <- selected_compound()
      shiny::req(compound)
      targets <- workspace()$targets
      targets <- targets[targets$compound_id == compound$compound_id[[1L]], , drop = FALSE]
      if (!nrow(targets)) return()
      for (ion_target_id in targets$ion_target_id) {
        save_ion_target_review_status(project()$root, ion_target_id, status, input$compound_review_note, "user")
      }
      refresh_after_review(message)
    }

    shiny::observeEvent(input$mark_compound_not_detected, {
      save_compound_target_status("not_detected", "Marked this compound's positive and negative Ion Targets as not detected.")
    })

    shiny::observeEvent(input$mark_compound_not_measured, {
      save_compound_target_status("not_measured", "Marked this compound's positive and negative Ion Targets as not measured.")
    })
  })
}

eic_review_empty_ui <- function(ns = NULL) {
  module_empty_project_ui(
    "chart-line",
    "Open a Project first",
    "EIC & MS2 Review reads XCMS candidate peaks already finished for this project.",
    ns = ns
  )
}

eic_review_workspace_ui <- function(ns, snapshot) {
  shiny::tagList(
    shiny::div(
      class = "page-heading eic-review-heading",
      shiny::div(
        shiny::h1("MS1 EIC & MS2 Review"),
        shiny::p("Review positive and negative full-gradient EIC and Source MS2 together per metabolite, and decide on the plots.")
      ),
      shiny::div(class = "project-status active", shiny::icon("folder-open"), shiny::span(snapshot$project$name[[1L]]))
    ),
    shiny::uiOutput(ns("summary_cards")),
    bslib::card(
      class = "eic-compound-card",
      bslib::card_header(shiny::strong("1. Metabolites")),
      bslib::card_body(
        shiny::div(
          class = "inline-alert eic-table-scope-note",
          shiny::icon("circle-info"),
          "Each metabolite is one row; ESI+ and ESI- Ion Targets, candidate peaks, and review status are summarized together."
        ),
        shiny::div(
          class = "review-filter-bar mb-2",
          shiny::radioButtons(
            ns("compound_status_filter"), NULL,
            choices = c("Pending" = "pending", "Reviewed" = "reviewed", "All" = "all"),
            selected = "pending", inline = TRUE
          )
        ),
        shinycssloaders::withSpinner(DT::dataTableOutput(ns("compound_table")), type = 4, color = "#176B87")
      )
    ),
    bslib::card(
      class = "eic-review-workspace-card",
      bslib::card_header(shiny::strong("2. Full-gradient EIC & Candidate Review")),
      bslib::card_body(
        shiny::uiOutput(ns("compound_context")),
        shiny::checkboxInput(ns("show_other_adducts"), "Show other adducts", value = FALSE),
        bslib::layout_columns(
          col_widths = c(6, 6),
          bslib::card(
            class = "eic-mode-plot-card positive",
            bslib::card_header(shiny::div(shiny::strong("ESI+ full-gradient EIC"), shiny::span("Candidate peaks are labeled P01, P02…"))),
            bslib::card_body(shinycssloaders::withSpinner(plotly::plotlyOutput(ns("positive_eic"), height = "360px"), type = 4, color = "#176B87"))
          ),
          bslib::card(
            class = "eic-mode-plot-card negative",
            bslib::card_header(shiny::div(shiny::strong("ESI- full-gradient EIC"), shiny::span("Candidate peaks are labeled N01, N02…"))),
            bslib::card_body(shinycssloaders::withSpinner(plotly::plotlyOutput(ns("negative_eic"), height = "360px"), type = 4, color = "#466A8A"))
          )
        ),
        shiny::uiOutput(ns("candidate_toolbar"))
      )
    ),
    shiny::uiOutput(ns("ms2_review_section"))
  )
}

eic_full_gradient_plot <- function(trace, candidates, ion_mode) {
  mode_label <- if (identical(ion_mode, "positive")) "ESI+" else "ESI-"
  mode_color <- if (identical(ion_mode, "positive")) "#176B87" else "#466A8A"
  extraction_error <- attr(trace, "extraction_error")
  if (!is.null(extraction_error)) {
    return(plotly::layout(plotly::plot_ly(), annotations = list(list(text = paste0(mode_label, " EIC extraction failed: ", extraction_error), showarrow = FALSE))))
  }
  if (isTRUE(attr(trace, "missing_primary"))) {
    return(plotly::layout(
      plotly::plot_ly(),
      annotations = list(list(text = eic_full_gradient_empty_message(ion_mode, missing_primary = TRUE), showarrow = FALSE)),
      xaxis = list(title = "RT (min)"), yaxis = list(title = "Intensity")
    ))
  }
  if (!nrow(trace)) {
    return(plotly::layout(
      plotly::plot_ly(),
      annotations = list(list(text = eic_full_gradient_empty_message(ion_mode), showarrow = FALSE)),
      xaxis = list(title = "RT (min)"), yaxis = list(title = "Intensity")
    ))
  }
  trace$hover <- paste0(
    trace$trace_label, "<br>RT ", format(round(trace$rt_min, 4), trim = TRUE),
    " min<br>Intensity ", format(round(trace$intensity), big.mark = ",", scientific = FALSE),
    "<br>Theoretical m/z ", format(round(trace$theoretical_mz, 6), trim = TRUE)
  )
  groups <- split(trace, trace$trace_label, drop = TRUE)
  palette <- grDevices::colorRampPalette(c(mode_color, "#7A9E9F", "#C77D14", "#7C6F9F"))(length(groups))
  plot <- plotly::plot_ly()
  for (i in seq_along(groups)) {
    group <- groups[[i]]
    plot <- plotly::add_trace(
      plot, data = group, x = ~rt_min, y = ~intensity, type = "scatter", mode = "lines",
      name = names(groups)[[i]],
      line = list(width = eic_trace_line_width(group$adduct[[1L]]), color = palette[[i]]),
      text = ~hover, hoverinfo = "text", inherit = FALSE
    )
  }
  if (nrow(candidates)) {
    markers <- do.call(rbind, lapply(seq_len(nrow(candidates)), function(i) {
      candidate <- candidates[i, , drop = FALSE]
      candidate_trace <- trace[trace$raw_file_id == candidate$raw_file_id[[1L]] & trace$ion_target_id == candidate$ion_target_id[[1L]], , drop = FALSE]
      marker_y <- if (nrow(candidate_trace)) candidate_trace$intensity[[which.min(abs(candidate_trace$rt_min - candidate$apex_rt_min[[1L]]))]] else 0
      data.frame(
        candidate_label = candidate$candidate_label[[1L]], rt_min = candidate$apex_rt_min[[1L]], intensity = marker_y,
        hover = paste0(candidate$candidate_label[[1L]], " · ", candidate$adduct[[1L]], "<br>", candidate$sample_name[[1L]],
                       "<br>RT ", round(candidate$apex_rt_min[[1L]], 4), " min<br>Observed m/z ", round(candidate$mz[[1L]], 6),
                       "<br>Error ", round(candidate$mass_error_ppm[[1L]], 2), " ppm<br>MS2 ", candidate$ms2_count[[1L]]),
        stringsAsFactors = FALSE
      )
    }))
    plot <- plotly::add_markers(
      plot, data = markers, x = ~rt_min, y = ~intensity,
      marker = list(color = "#D88A0B", size = 10, symbol = "diamond", line = list(color = "#FFFFFF", width = 1)),
      text = ~hover, hoverinfo = "text", inherit = FALSE, showlegend = FALSE
    )
    plot <- plotly::add_text(
      plot, data = markers, x = ~rt_min, y = ~intensity, text = ~candidate_label,
      textposition = "top center", textfont = list(color = "#9A5A08", size = 11),
      hoverinfo = "skip", inherit = FALSE, showlegend = FALSE
    )
  }
  plotly::layout(
    plot, xaxis = list(title = "RT (min)", range = range(trace$rt_min, finite = TRUE)),
    yaxis = list(title = "Intensity", rangemode = "tozero"),
    legend = list(orientation = "h", x = 0, y = -0.24, font = list(size = 9)),
    margin = list(l = 70, r = 20, t = 20, b = 92), hovermode = "closest"
  )
}

ms2_stick_plot <- function(peaks, spectrum_id) {
  if (!nrow(peaks)) return(plotly::layout(plotly::plot_ly(), annotations = list(list(text = "Spectrum has no peaks", showarrow = FALSE))))
  max_intensity <- max(peaks$intensity, na.rm = TRUE)
  peaks$relative_intensity <- if (max_intensity > 0) peaks$intensity / max_intensity * 100 else 0
  if (!"formula" %in% names(peaks)) peaks$formula <- ""
  if (!"formula_dppm" %in% names(peaks)) peaks$formula_dppm <- NA_real_
  peaks$hover <- ifelse(
    nzchar(peaks$formula),
    paste0("m/z ", format(round(peaks$mz, 5), trim = TRUE), "<br>Relative intensity ", round(peaks$relative_intensity, 1), "%<br>Formula ", peaks$formula, "<br>Error ", round(peaks$formula_dppm, 2), " ppm"),
    paste0("m/z ", format(round(peaks$mz, 5), trim = TRUE), "<br>Relative intensity ", round(peaks$relative_intensity, 1), "%<br>Formula unexplained")
  )
  labels <- peaks[nzchar(peaks$formula), , drop = FALSE]
  if (nrow(labels)) {
    labels <- head(labels[order(labels$relative_intensity, decreasing = TRUE), , drop = FALSE], 12L)
    labels$label <- labels$formula
  } else {
    labels <- NULL
  }
  ms2_centroid_stick_plot(
    peaks$mz, peaks$intensity,
    color = ifelse(nzchar(peaks$formula), "#176B87", "#94A3B8"),
    hover = peaks$hover, labels = labels, title = spectrum_id
  )
}
