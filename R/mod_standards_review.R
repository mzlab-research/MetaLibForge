mod_standards_review_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "standards-review-page", shiny::uiOutput(ns("workspace")))
}

mod_standards_review_server <- function(id, current_project, current_batch_id,
                                        active_step = NULL, on_continue_commit = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    refresh <- shiny::reactiveVal(0L)
    active_import_row_id <- shiny::reactiveVal(NULL)
    auto_initialized_batches <- shiny::reactiveVal(character())

    context <- shiny::reactive({
      refresh()
      project <- current_project()
      batch_id <- current_batch_id()
      if (is.null(project) || is.null(batch_id) || !nzchar(batch_id)) return(NULL)
      list(project = project, batch_id = batch_id)
    })

    shiny::observe({
      value <- context()
      if (is.null(value)) return()
      if (!is.null(active_step) && !identical(active_step(), "review")) return()
      done_ids <- shiny::isolate(auto_initialized_batches())
      if (value$batch_id %in% done_ids) return()
      eligibility <- tryCatch(review_eligibility(value$project$root, value$batch_id), error = function(e) NULL)
      if (is.null(eligibility) || !isTRUE(eligibility$eligible)) return()
      started <- !is.na(eligibility$batch$review_started_at[[1L]]) &&
        nzchar(eligibility$batch$review_started_at[[1L]])
      auto_initialized_batches(unique(c(done_ids, value$batch_id)))
      if (!started) {
        tryCatch({
          start_standard_review(value$project$root, value$batch_id)
          refresh(refresh() + 1L)
        }, error = function(e) NULL)
      }
    })

    review <- shiny::reactive({
      value <- context()
      if (is.null(value)) return(NULL)
      tryCatch(get_standard_review(value$project$root, value$batch_id), error = function(e) NULL)
    })

    included_rows <- shiny::reactive({
      result <- review()
      if (is.null(result)) return(data.frame())
      result$rows[result$rows$validation_disposition == "included", , drop = FALSE]
    })

    visible_rows <- shiny::reactive({
      rows <- included_rows()
      if (!nrow(rows)) return(rows)
      filter_review_rows(rows, input$review_filter %||% "all")
    })

    selected_import_row_id <- shiny::reactive({
      rows <- visible_rows()
      if (!nrow(rows)) return(NULL)
      active <- active_import_row_id()
      if (!is.null(active) && active %in% rows$import_row_id) return(active)
      selected <- input$review_rows_dt_rows_selected
      if (length(selected) && selected[[1L]] <= nrow(rows)) return(rows$import_row_id[[selected[[1L]]]])
      rows$import_row_id[[1L]]
    })

    shiny::observeEvent(input$review_rows_dt_rows_selected, {
      rows <- visible_rows()
      selected <- input$review_rows_dt_rows_selected
      if (nrow(rows) && length(selected)) {
        idx <- selected[[length(selected)]]
        if (idx >= 1L && idx <= nrow(rows)) {
          active_import_row_id(rows$import_row_id[[idx]])
        }
      }
    })

    shiny::observeEvent(current_batch_id(), active_import_row_id(NULL), ignoreInit = TRUE)

    selected_detail <- shiny::reactive({
      value <- context()
      import_row_id <- selected_import_row_id()
      if (is.null(value) || is.null(import_row_id)) return(NULL)
      tryCatch(get_standard_review(value$project$root, value$batch_id, import_row_id), error = function(e) NULL)
    })

    show_error <- function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = 9)
    bump <- function(message = NULL) {
      refresh(refresh() + 1L)
      if (!is.null(message)) shiny::showNotification(message, type = "message", duration = 5)
    }

    advance_after_decision <- function(project_root, batch_id, decided_id, prev_visible_ids) {
      if (!isTRUE(input$auto_advance_review %||% TRUE)) return(invisible())
      updated <- tryCatch(get_standard_review(project_root, batch_id), error = function(e) NULL)
      if (is.null(updated)) return(invisible())
      inc <- updated$rows[updated$rows$validation_disposition == "included", , drop = FALSE]
      next_rows <- filter_review_rows(inc, input$review_filter %||% "all")
      next_id <- next_undecided_import_row_id(next_rows, decided_id, prev_visible_ids)
      if (!is.null(next_id)) active_import_row_id(next_id)
    }

    output$workspace <- shiny::renderUI({
      value <- context()
      if (is.null(value)) return(standards_no_batch_ui("Open a compound import batch first."))
      eligibility <- review_eligibility(value$project$root, value$batch_id)
      result <- review()
      if (is.null(result)) return(standards_no_batch_ui("Cannot read review data for the current batch."))
      started <- !is.na(result$batch$review_started_at[[1L]]) && nzchar(result$batch$review_started_at[[1L]])
      summary <- result$summary
      inc <- included_rows()
      filter_choices <- review_filter_choices(inc)
      current_filter <- input$review_filter %||% "all"
      if (!current_filter %in% unname(filter_choices)) current_filter <- "all"

      shiny::tagList(
        review_guided_banner_ui(
          ns = ns,
          eligibility = eligibility,
          started = started,
          summary = summary,
          has_continue_commit = !is.null(on_continue_commit)
        ),
        shiny::div(
          class = "review-filter-bar",
          shiny::radioButtons(
            ns("review_filter"), NULL,
            choices = filter_choices,
            selected = current_filter,
            inline = TRUE
          )
        ),
        shiny::div(
          class = "review-table-shell",
          DT::dataTableOutput(ns("review_rows_dt"), width = "100%")
        ),
        shiny::uiOutput(ns("review_detail"))
      )
    })

    shiny::observeEvent(input$start_review, {
      value <- context()
      if (is.null(value)) return()
      tryCatch({
        start_standard_review(value$project$root, value$batch_id)
        bump("In-project duplicate checks refreshed.")
      }, error = show_error)
    })

    shiny::observeEvent(input$bulk_accept_review, {
      value <- context()
      if (is.null(value)) return()
      tryCatch({
        result <- bulk_accept_high_confidence_review(value$project$root, value$batch_id)
        inc <- result$review$rows[result$review$rows$validation_disposition == "included", , drop = FALSE]
        remaining <- inc[inc$review_status %in% c("pending", "needs_review"), , drop = FALSE]
        if (nrow(remaining) > 0L) {
          shiny::updateRadioButtons(session, "review_filter", selected = "needs_review")
          active_import_row_id(remaining$import_row_id[[1L]])
        }
        bump(paste0(
          "Approved ", result$accepted, " safe unique ",
          ifelse(result$accepted == 1L, "compound", "compounds"),
          if (nrow(remaining) > 0L) paste0("; showing ", nrow(remaining), " remaining for review.") else "; all compounds are now decided."
        ))
      }, error = show_error)
    })

    shiny::observeEvent(input$continue_to_commit, {
      if (is.function(on_continue_commit)) on_continue_commit()
    })

    output$download_review_list <- shiny::downloadHandler(
      filename = function() {
        value <- context()
        paste0(value$batch_id %||% "compounds", "_review.csv")
      },
      content = function(file) {
        rows <- visible_rows()
        utils::write.csv(rows, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      }
    )

    output$review_rows_dt <- DT::renderDT({
      rows <- visible_rows()
      if (!nrow(rows)) {
        return(DT::datatable(
          data.frame(Message = "No compounds under the current filter."),
          options = list(dom = "t"),
          rownames = FALSE
        ))
      }
      active_id <- shiny::isolate(selected_import_row_id())
      selected_idx <- which(rows$import_row_id == active_id)
      if (!length(selected_idx)) selected_idx <- 1L

      view <- data.frame(
        Row = rows$row_number,
        `Uploaded Name` = rows$input_name,
        `Matched Name` = blank_dash(rows$resolved_name),
        Formula = blank_dash(rows$molecular_formula),
        Source = review_provider_label(rows$provider),
        Status = mapply(
          review_row_alert_label,
          resolution_status = rows$resolution_status,
          candidate_count = rows$candidate_count,
          duplicate_count = rows$duplicate_count,
          review_issue_count = rows$review_issue_count,
          provider = rows$provider,
          matched_compound_id = rows$matched_compound_id,
          USE.NAMES = FALSE
        ),
        Decision = mapply(
          review_decision_short_label,
          review_status = rows$review_status,
          final_action = rows$final_action,
          USE.NAMES = FALSE
        ),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      DT::datatable(
        view, rownames = FALSE,
        selection = list(mode = "single", selected = selected_idx[[1L]], target = "row"),
        class = "compact stripe hover",
        width = "100%", extensions = "FixedColumns",
        options = list(
          pageLength = 10, lengthMenu = c(10, 25, 50, 100),
          scrollX = TRUE, autoWidth = FALSE,
          order = list(list(0, "asc")), fixedColumns = list(leftColumns = 2)
        )
      )
    }, server = FALSE)

    shiny::observeEvent(input$candidate_to_select, {
      value <- context()
      detail <- selected_detail()
      wanted <- trim_to_null(input$candidate_to_select)
      if (is.null(value) || is.null(detail) || is.null(wanted)) return()
      current_id <- selected_review_candidate_id(detail)
      if (identical(current_id, wanted)) return()
      tryCatch({
        select_standard_candidate(
          value$project$root, value$batch_id,
          detail$selected_row$import_row_id[[1L]], wanted
        )
        refresh(refresh() + 1L)
      }, error = show_error)
    }, ignoreInit = TRUE)

    output$review_detail <- shiny::renderUI({
      detail <- selected_detail()
      if (is.null(detail)) {
        return(shiny::div(
          class = "issue-action-empty",
          shiny::icon("arrow-pointer"),
          "Select a compound in the table above to review."
        ))
      }
      row <- detail$selected_row
      candidates <- detail$candidates
      selected_candidate <- selected_review_candidate_id(detail)
      preview_candidate <- review_preview_candidate(candidates, selected_candidate)
      fields <- detail$fields
      evidence <- review_identity_evidence(row, candidates)
      show_identity_conflict <- identical(row$resolution_status[[1L]], "conflict") ||
        length(evidence$conflict_fields) > 0L
      manual_override_count <- sum(fields$final_source %in% c("manual", "project"), na.rm = TRUE)

      bslib::card(
        class = "review-detail-card review-compact-card",
        bslib::card_header(
          class = "review-compact-header",
          shiny::div(
            class = "review-compact-title-group",
            shiny::span(class = "review-row-chip", paste0("#", row$row_number[[1L]])),
            shiny::strong(class = "review-compound-title", row$name[[1L]]),
            review_identity_pill_ui(row, candidates, selected_candidate, show_identity_conflict),
            review_duplicate_pill_ui(detail$duplicates),
            review_saved_decision_pill_ui(row)
          ),
          shiny::div(
            class = "review-compact-header-actions",
            shiny::actionButton(
              ns("open_field_editor_modal"),
              if (manual_override_count > 0L) paste0("Edit fields (", manual_override_count, ")") else "Edit fields",
              class = "btn-outline-secondary btn-sm",
              icon = shiny::icon("pen")
            )
          )
        ),
        bslib::card_body(
          class = "review-compact-body",
          if (nrow(detail$review_issues)) shiny::div(
            class = "inline-alert warning review-routed-warning",
            shiny::icon("triangle-exclamation"),
            shiny::div(
              shiny::strong("Validation note to confirm"),
              shiny::tags$ul(lapply(seq_len(nrow(detail$review_issues)), function(i) {
                issue <- detail$review_issues[i, , drop = FALSE]
                shiny::tags$li(
                  shiny::strong(paste0(issue$issue_type[[1L]], ": ")),
                  issue$message[[1L]]
                )
              }))
            )
          ) else NULL,
          if (show_identity_conflict) shiny::div(
            class = "inline-alert warning review-identity-conflict",
            shiny::icon("triangle-exclamation"),
            shiny::div(
              shiny::strong(if (nzchar(evidence$message)) evidence$message else "Candidate differs from uploaded identifier."),
              shiny::span(" Choose which candidate to adopt below, or use Edit fields to override an individual field.")
            )
          ) else NULL,
          if (nrow(candidates) > 1L) review_candidate_cards_ui(ns, candidates, selected_candidate) else NULL,
          review_compact_identity_grid_ui(row, fields, preview_candidate),
          shiny::uiOutput(ns("duplicate_decision_panel")),
          shiny::div(
            class = "review-compact-footer",
            shiny::div(
              class = "review-footer-left",
              shiny::checkboxInput(
                ns("auto_advance_review"),
                "Auto-advance to next undecided compound",
                value = isTRUE(input$auto_advance_review %||% TRUE)
              ),
              if (identical(row$review_status[[1L]], "rejected") && !is.null(trim_to_null(row$review_note[[1L]]))) {
                shiny::span(class = "review-rejected-reason", paste0("Rejected reason: ", row$review_note[[1L]]))
              } else NULL
            ),
            shiny::uiOutput(ns("review_decision_actions"))
          )
        )
      )
    })

    shiny::observeEvent(input$open_field_editor_modal, {
      detail <- selected_detail()
      if (is.null(detail)) return()
      row <- detail$selected_row
      shiny::showModal(shiny::modalDialog(
        title = paste0("Edit fields · ", row$name[[1L]], " (", row$import_row_id[[1L]], ")"),
        size = "l",
        easyClose = TRUE,
        shiny::p(
          class = "text-muted small",
          "Override individual fields only when needed. Saving records field-level provenance, re-runs duplicate checks, and resets any previous final decision for this compound."
        ),
        shiny::uiOutput(ns("existing_record_hint")),
        shiny::div(class = "standards-table-scroll", shiny::tableOutput(ns("review_fields_table"))),
        shiny::div(
          class = "review-field-editor",
          shiny::selectInput(
            ns("review_field_name"),
            "Field to edit",
            choices = stats::setNames(review_compound_fields(), review_field_label(review_compound_fields()))
          ),
          shiny::uiOutput(ns("review_field_source_control")),
          shiny::textInput(ns("review_field_value"), "Final Value"),
          shiny::div(
            class = "review-inline-actions",
            shiny::actionButton(
              ns("apply_review_field_source"),
              "Adopt selected source",
              class = "btn-outline-primary btn-sm",
              icon = shiny::icon("arrow-turn-down")
            ),
            shiny::actionButton(
              ns("save_review_field"),
              "Save manual value",
              class = "btn-primary btn-sm",
              icon = shiny::icon("floppy-disk")
            )
          )
        ),
        footer = shiny::modalButton("Done")
      ))
    })

    output$identity_comparison_table <- shiny::renderTable({
      detail <- selected_detail(); shiny::req(detail)
      evidence <- review_identity_evidence(detail$selected_row, detail$candidates)
      view <- evidence$comparison
      candidate_cols <- grep("^candidate_", names(view), value = TRUE)
      labels <- c("Field", "Uploaded value")
      if (length(candidate_cols)) labels <- c(labels, paste("Candidate", seq_along(candidate_cols)))
      labels <- c(labels, "Conflict")
      view$mismatch <- ifelse(view$mismatch, "Yes", "")
      names(view) <- labels
      view
    }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "xs", na = "")

    output$review_fields_table <- shiny::renderTable({
      detail <- selected_detail(); shiny::req(detail)
      view <- detail$fields[, c("field_name", "input_value", "suggested_value", "existing_value", "final_value", "final_source"), drop = FALSE]
      view$field_name <- review_field_label(view$field_name)
      for (col in c("input_value", "suggested_value", "existing_value", "final_value")) {
        view[[col]] <- truncate_field_display(view[[col]], 72L)
      }
      names(view) <- c("Field", "Uploaded", "Candidate", "Project Match", "Final Value", "Source")
      view
    }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "xs", na = "")

    output$existing_record_hint <- shiny::renderUI({
      detail <- selected_detail(); shiny::req(detail)
      fields <- detail$fields
      record_id <- unique(fields$existing_record_id)
      status <- unique(fields$existing_record_status)
      if (!length(record_id) || is.na(record_id[[1L]])) return(NULL)
      if (identical(status[[1L]], "suggested")) {
        shiny::div(
          class = "inline-alert warning",
          shiny::icon("lightbulb"),
          paste0("Project Match values come from duplicate candidate ", record_id[[1L]], " for comparison only.")
        )
      } else {
        shiny::div(class = "inline-alert success", shiny::icon("link"), paste0("Project Match values come from ", record_id[[1L]], "."))
      }
    })

    output$review_field_source_control <- shiny::renderUI({
      detail <- selected_detail(); shiny::req(detail, input$review_field_name)
      field <- detail$fields[detail$fields$field_name == input$review_field_name, , drop = FALSE]
      if (nrow(field) != 1L) return(NULL)
      choices <- review_field_source_choices(input$review_field_name, field, detail$candidates)
      if (!length(choices)) return(shiny::p(class = "text-muted small", "No source value available; type a manual value."))
      shiny::selectInput(ns("review_field_source"), "Adopt from source", choices = choices, width = "100%")
    })

    shiny::observeEvent(list(input$review_field_name, selected_import_row_id()), {
      detail <- selected_detail()
      if (is.null(detail) || is.null(input$review_field_name)) return()
      row <- detail$fields[detail$fields$field_name == input$review_field_name, , drop = FALSE]
      value <- if (nrow(row)) row$final_value[[1L]] else ""
      shiny::updateTextInput(session, "review_field_value", value = value %||% "")
    }, ignoreInit = FALSE)

    shiny::observeEvent(input$save_review_field, {
      value <- context(); import_row_id <- selected_import_row_id()
      if (is.null(value) || is.null(import_row_id) || is.null(input$review_field_name)) return()
      tryCatch({
        values <- stats::setNames(list(input$review_field_value), input$review_field_name)
        save_review_field_values(value$project$root, value$batch_id, import_row_id, values)
        bump("Saved manual field value and refreshed duplicate checks.")
      }, error = show_error)
    })

    shiny::observeEvent(input$apply_review_field_source, {
      value <- context(); import_row_id <- selected_import_row_id()
      if (is.null(value) || is.null(import_row_id) || is.null(input$review_field_name) || is.null(input$review_field_source)) {
        shiny::showNotification("No source available to adopt for this field.", type = "warning")
        return()
      }
      tryCatch({
        select_review_field_source(
          value$project$root, value$batch_id, import_row_id,
          input$review_field_name, input$review_field_source
        )
        bump("Adopted selected field source and refreshed duplicate checks.")
      }, error = show_error)
    })

    current_recommendation <- shiny::reactive({
      detail <- selected_detail(); shiny::req(detail)
      recommended_standard_review_action(detail)
    })

    output$review_recommendation_panel <- shiny::renderUI({
      detail <- selected_detail(); shiny::req(detail)
      if (!nrow(detail$candidates) && is.na(detail$selected_row$selected_candidate_fk[[1L]])) {
        return(shiny::div(
          class = "review-decision-recommendation warning",
          shiny::icon("circle-exclamation"),
          shiny::div(shiny::strong("Confirm chemical identity first"))
        ))
      }
      presentation <- review_action_presentation(current_recommendation())
      shiny::div(
        class = paste("review-decision-recommendation", presentation$tone),
        shiny::icon(presentation$icon),
        shiny::div(shiny::strong(presentation$title), shiny::p(presentation$description))
      )
    })

    output$review_decision_actions <- shiny::renderUI({
      detail <- selected_detail(); shiny::req(detail)
      presentation <- review_action_presentation(current_recommendation())
      has_candidate <- nrow(detail$candidates) > 0L || !is.na(detail$selected_row$selected_candidate_fk[[1L]])
      shiny::div(
        class = "review-decision-actions",
        if (has_candidate && !is.null(presentation$button)) {
          shiny::actionButton(
            ns("approve_review_decision"),
            presentation$button,
            class = "btn-success",
            icon = shiny::icon("check")
          )
        } else NULL,
        shiny::actionButton(ns("skip_review_record"), "Skip", class = "btn-outline-secondary", icon = shiny::icon("forward")),
        shiny::actionButton(ns("reject_review_record"), "Reject", class = "btn-outline-danger", icon = shiny::icon("ban"))
      )
    })

    output$duplicate_decision_panel <- shiny::renderUI({
      detail <- selected_detail()
      if (is.null(detail)) return(NULL)
      matches <- detail$duplicates
      if (!nrow(matches)) return(NULL)
      compound <- matches[matches$matched_entity_type == "compound", , drop = FALSE]
      if (!nrow(compound)) return(NULL)
      unique_hits <- compound[!duplicated(compound$matched_entity_public_id), , drop = FALSE]
      strong <- review_strong_compound_duplicate(matches)
      shiny::div(
        class = paste("review-duplicate-alert", if (strong) "strong" else "connectivity"),
        shiny::icon(if (strong) "ban" else "triangle-exclamation"),
        shiny::div(
          shiny::strong(
            if (strong) "Already committed in this project — duplicate addition is blocked"
            else "Same molecular connectivity found in project — verify stereochemistry before approving"
          ),
          shiny::div(
            class = "review-duplicate-hit-list",
            lapply(seq_len(nrow(unique_hits)), function(i) {
              hit <- unique_hits[i, , drop = FALSE]
              reasons <- unique(vapply(
                compound$match_type[compound$matched_entity_public_id == hit$matched_entity_public_id[[1L]]],
                duplicate_match_label,
                character(1L)
              ))
              shiny::span(
                class = "review-duplicate-hit-pill",
                paste0(hit$matched_entity_public_id[[1L]], " · ", hit$matched_name[[1L]], " (", paste(reasons, collapse = ", "), ")")
              )
            })
          ),
          shiny::p(
            if (strong) "Import only adds new compounds. Click Skip or Reject below."
            else "InChIKey first block matches, but stereochemistry or charge may differ."
          )
        )
      )
    })

    shiny::observeEvent(input$approve_review_decision, {
      value <- context(); import_row_id <- selected_import_row_id()
      if (is.null(value) || is.null(import_row_id)) return()
      prev_ids <- visible_rows()$import_row_id
      detail <- selected_detail()
      chosen_candidate <- trim_to_null(input$candidate_to_select) %||%
        selected_review_candidate_id(detail) %||%
        (if (!is.null(detail) && nrow(detail$candidates) == 1L) detail$candidates$candidate_id[[1L]] else NULL)
      tryCatch({
        approved <- approve_recommended_standard_review(
          value$project$root, value$batch_id, import_row_id,
          candidate_id = chosen_candidate,
          note = input$review_decision_note
        )
        advance_after_decision(value$project$root, value$batch_id, import_row_id, prev_ids)
        bump(review_action_presentation(approved$recommendation)$success)
      }, error = show_error)
    })

    shiny::observeEvent(input$skip_review_record, {
      value <- context(); import_row_id <- selected_import_row_id()
      if (is.null(value) || is.null(import_row_id)) return()
      prev_ids <- visible_rows()$import_row_id
      tryCatch({
        set_standard_review_decision(value$project$root, value$batch_id, import_row_id, "skip", note = input$review_decision_note)
        advance_after_decision(value$project$root, value$batch_id, import_row_id, prev_ids)
        bump("Marked as Skip.")
      }, error = show_error)
    })

    shiny::observeEvent(input$reject_review_record, {
      value <- context(); detail <- selected_detail()
      if (is.null(value) || is.null(detail)) return()
      import_row_id <- detail$selected_row$import_row_id[[1L]]
      direct_note <- trim_to_null(input$review_decision_note)
      if (!is.null(direct_note)) {
        prev_ids <- visible_rows()$import_row_id
        tryCatch({
          set_standard_review_decision(value$project$root, value$batch_id, import_row_id, "reject", note = direct_note)
          advance_after_decision(value$project$root, value$batch_id, import_row_id, prev_ids)
          bump("Record rejected.")
        }, error = show_error)
        return()
      }
      existing_reason <- if (identical(detail$selected_row$review_status[[1L]], "rejected")) {
        detail$selected_row$review_note[[1L]] %||% ""
      } else {
        ""
      }
      shiny::showModal(shiny::modalDialog(
        title = paste0("Reject · ", detail$selected_row$name[[1L]]),
        easyClose = TRUE,
        shiny::p(class = "text-muted small", "Rejected compounds will not be added to the project. A brief reason is required for the audit record."),
        shiny::textAreaInput(
          ns("reject_modal_reason"),
          "Rejection reason *",
          value = existing_reason,
          rows = 2,
          placeholder = "e.g. duplicate standard, wrong chemical identity, excluded from panel"
        ),
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton(ns("confirm_reject_record"), "Confirm Reject", class = "btn-danger", icon = shiny::icon("ban"))
        )
      ))
    })

    shiny::observeEvent(input$confirm_reject_record, {
      value <- context(); import_row_id <- selected_import_row_id()
      if (is.null(value) || is.null(import_row_id)) return()
      prev_ids <- visible_rows()$import_row_id
      tryCatch({
        set_standard_review_decision(
          value$project$root, value$batch_id, import_row_id,
          "reject", note = input$reject_modal_reason
        )
        shiny::removeModal()
        advance_after_decision(value$project$root, value$batch_id, import_row_id, prev_ids)
        bump("Record rejected.")
      }, error = show_error)
    })

    invisible(list(refresh = shiny::reactive(refresh()), review = review))
  })
}

filter_review_rows <- function(rows, filter) {
  if (!nrow(rows)) return(rows)
  if (identical(filter, "needs_review")) {
    return(rows[rows$review_status %in% c("pending", "needs_review"), , drop = FALSE])
  }
  if (identical(filter, "ambiguous")) {
    return(rows[rows$resolution_status %in% c("ambiguous", "conflict", "not_found"), , drop = FALSE])
  }
  if (identical(filter, "duplicates")) {
    return(rows[rows$duplicate_count > 0L, , drop = FALSE])
  }
  if (identical(filter, "ready")) {
    return(rows[rows$review_status %in% c("approved", "rejected") & !is.na(rows$final_action), , drop = FALSE])
  }
  rows
}

review_filter_choices <- function(rows) {
  n_all <- nrow(rows)
  n_needs <- sum(rows$review_status %in% c("pending", "needs_review"))
  n_ambig <- sum(rows$resolution_status %in% c("ambiguous", "conflict", "not_found"))
  n_dup <- sum(rows$duplicate_count > 0L)
  n_ready <- sum(rows$review_status %in% c("approved", "rejected") & !is.na(rows$final_action))
  stats::setNames(
    c("all", "needs_review", "ambiguous", "duplicates", "ready"),
    c(
      paste0("All (", n_all, ")"),
      paste0("Needs review (", n_needs, ")"),
      paste0("Multi-hit / conflict / unfound (", n_ambig, ")"),
      paste0("Duplicates (", n_dup, ")"),
      paste0("Decided (", n_ready, ")")
    )
  )
}

next_undecided_import_row_id <- function(next_rows, decided_id, prev_visible_ids = character()) {
  if (!nrow(next_rows)) return(NULL)
  undecided <- next_rows$import_row_id[next_rows$review_status %in% c("pending", "needs_review")]
  if (!length(undecided)) {
    if (!is.null(decided_id) && decided_id %in% next_rows$import_row_id) return(decided_id)
    return(next_rows$import_row_id[[1L]])
  }
  pos <- match(decided_id, prev_visible_ids)
  if (!is.na(pos) && pos < length(prev_visible_ids)) {
    after_ids <- prev_visible_ids[(pos + 1L):length(prev_visible_ids)]
    hit <- intersect(after_ids, undecided)
    if (length(hit)) return(hit[[1L]])
  }
  undecided[[1L]]
}

review_guided_banner_ui <- function(ns, eligibility, started, summary, has_continue_commit = FALSE) {
  if (!isTRUE(eligibility$eligible)) {
    return(shiny::div(
      class = "validation-routing-banner blocked",
      shiny::div(
        shiny::icon("circle-exclamation"),
        shiny::div(
          shiny::strong("This batch cannot enter review yet"),
          shiny::p(paste(eligibility$reasons, collapse = " "))
        )
      )
    ))
  }

  secondary_actions <- list(
    shiny::actionButton(
      ns("start_review"),
      if (started) "Re-check duplicates" else "Start Review",
      class = "btn-outline-secondary btn-sm",
      icon = shiny::icon("rotate")
    ),
    shiny::downloadButton(ns("download_review_list"), "Export CSV", class = "btn-outline-secondary btn-sm")
  )

  if (started && summary$auto_resolved > 0L) {
    remaining_manual <- max(0L, summary$needs_review - summary$auto_resolved)
    return(shiny::div(
      class = "validation-routing-banner ready review-guided-banner",
      shiny::div(
        shiny::icon("wand-magic-sparkles"),
        shiny::div(
          shiny::strong(paste0(
            summary$auto_resolved, " safe unique ",
            ifelse(summary$auto_resolved == 1L, "compound is", "compounds are"),
            " ready for 1-click approval"
          )),
          shiny::p(paste0(
            "Approves unique high-confidence matches with no conflicts or duplicates",
            if (remaining_manual > 0L) paste0(", then focuses on the remaining ", remaining_manual, " for manual check.") else "."
          ))
        )
      ),
      shiny::div(
        class = "validation-routing-actions",
        shiny::actionButton(
          ns("bulk_accept_review"),
          paste0("Approve ", summary$auto_resolved, " safe ", ifelse(summary$auto_resolved == 1L, "compound", "compounds")),
          class = "btn-primary btn-sm",
          icon = shiny::icon("check-double")
        ),
        secondary_actions
      )
    ))
  }

  if (started && summary$needs_review == 0L && summary$total > 0L) {
    return(shiny::div(
      class = "validation-routing-banner ready review-guided-banner",
      shiny::div(
        shiny::icon("circle-check"),
        shiny::div(
          shiny::strong(paste0("All ", summary$total, " ", ifelse(summary$total == 1L, "compound", "compounds"), " decided — ready to Commit")),
          shiny::p("Proceed to Step 4 Commit to write approved compounds into this project.")
        )
      ),
      shiny::div(
        class = "validation-routing-actions",
        if (isTRUE(has_continue_commit)) {
          shiny::actionButton(ns("continue_to_commit"), "Continue to Commit", class = "btn-success btn-sm", icon = shiny::icon("arrow-right"))
        } else NULL,
        secondary_actions
      )
    ))
  }

  shiny::div(
    class = "validation-routing-banner ready review-guided-banner",
    shiny::div(
      shiny::icon("code-compare"),
      shiny::div(
        shiny::strong(paste0(
          summary$needs_review, " ",
          ifelse(summary$needs_review == 1L, "compound needs", "compounds need"),
          " your review"
        )),
        shiny::p("Check the matched chemical identity below, then click Approve & add, Skip, or Reject.")
      )
    ),
    shiny::div(
      class = "validation-routing-actions",
      secondary_actions
    )
  )
}

blank_dash <- function(x) {
  if (is.null(x) || !length(x)) return("—")
  value <- as.character(x)
  ifelse(is.na(value) | !nzchar(trimws(value)), "—", value)
}

truncate_field_display <- function(x, max_chars = 72L) {
  value <- as.character(x)
  out <- ifelse(is.na(value), NA_character_, value)
  long <- !is.na(out) & nchar(out) > max_chars
  out[long] <- paste0(substr(out[long], 1L, max_chars - 1L), "…")
  out
}

review_provider_label <- function(provider) {
  value <- as.character(provider)
  out <- rep("—", length(value))
  valid <- !is.na(value) & nzchar(trimws(value))
  out[valid & value == "pubchem"] <- "PubChem"
  out[valid & value == "cir"] <- "CIR"
  out[valid & value == "manual"] <- "Uploaded values"
  other <- valid & !value %in% c("pubchem", "cir", "manual")
  out[other] <- value[other]
  out
}

review_row_alert_label <- function(resolution_status, candidate_count, duplicate_count,
                                   review_issue_count, provider, matched_compound_id) {
  if (!is.na(duplicate_count) && duplicate_count > 0L) {
    if (!is.na(matched_compound_id) && nzchar(matched_compound_id)) {
      return(paste0("Duplicate (", matched_compound_id, ")"))
    }
    return(paste0("Duplicate match (", duplicate_count, ")"))
  }
  if (identical(resolution_status, "conflict")) return("Differs from upload")
  if (identical(resolution_status, "ambiguous") || (!is.na(candidate_count) && candidate_count > 1L)) {
    return(paste0("Choose candidate (", candidate_count, ")"))
  }
  if (identical(resolution_status, "not_found") || identical(provider, "manual")) {
    return("Uploaded values only")
  }
  if (!is.na(review_issue_count) && review_issue_count > 0L) return("Validation note")
  "Unique match"
}

review_decision_short_label <- function(review_status, final_action) {
  action <- trim_to_null(final_action)
  if (identical(review_status, "rejected") || identical(action, "reject")) return("Rejected")
  if (identical(review_status, "approved") && identical(action, "skip")) return("Skipped")
  if (identical(review_status, "approved") && identical(action, "add_new")) return("Approved")
  "Pending"
}

review_preview_candidate <- function(candidates, selected_candidate_id) {
  if (is.null(candidates) || !nrow(candidates)) return(data.frame())
  if (!is.null(selected_candidate_id)) {
    hit <- candidates[candidates$candidate_id == selected_candidate_id, , drop = FALSE]
    if (nrow(hit)) return(hit[1L, , drop = FALSE])
  }
  candidates[1L, , drop = FALSE]
}

review_identity_pill_ui <- function(row, candidates, selected_candidate, show_conflict) {
  if (show_conflict) {
    return(shiny::span(class = "review-section-state warning", shiny::icon("triangle-exclamation"), "Differs from upload"))
  }
  if (nrow(candidates) > 1L && is.null(selected_candidate)) {
    return(shiny::span(
      class = "review-section-state warning",
      shiny::icon("code-branch"),
      paste0("Choose 1 of ", nrow(candidates), " candidates")
    ))
  }
  effective_cand <- review_preview_candidate(candidates, selected_candidate)
  if (nrow(effective_cand)) {
    prov <- effective_cand$provider[[1L]]
    if (identical(prov, "manual")) {
      return(shiny::span(class = "review-section-state neutral", shiny::icon("file-lines"), "Uploaded values"))
    }
    label <- if (nrow(candidates) > 1L) {
      paste0("Selected: ", review_provider_label(prov))
    } else {
      paste0("Unique ", review_provider_label(prov), " match")
    }
    return(shiny::span(class = "review-section-state success", shiny::icon("circle-check"), label))
  }
  shiny::span(class = "review-section-state warning", shiny::icon("circle-exclamation"), "Select candidate")
}

review_duplicate_pill_ui <- function(duplicates) {
  if (is.null(duplicates) || !nrow(duplicates)) {
    return(shiny::span(class = "review-section-state success", shiny::icon("shield-halved"), "No duplicate"))
  }
  if (review_strong_compound_duplicate(duplicates)) {
    first_id <- duplicates$matched_entity_public_id[[1L]]
    return(shiny::span(class = "review-section-state danger", shiny::icon("ban"), paste0("Duplicate: ", first_id)))
  }
  shiny::span(class = "review-section-state warning", shiny::icon("clone"), "Connectivity match")
}

review_saved_decision_pill_ui <- function(row) {
  action <- trim_to_null(row$final_action[[1L]])
  status <- row$review_status[[1L]]
  if (identical(status, "rejected") || identical(action, "reject")) {
    return(shiny::span(class = "review-section-state danger", shiny::icon("ban"), "Rejected"))
  }
  if (identical(status, "approved") && identical(action, "skip")) {
    return(shiny::span(class = "review-section-state neutral", shiny::icon("forward"), "Skipped"))
  }
  if (identical(status, "approved") && identical(action, "add_new")) {
    return(shiny::span(class = "review-section-state success", shiny::icon("clipboard-check"), "Approved"))
  }
  NULL
}

review_candidate_cards_ui <- function(ns, candidates, selected_candidate) {
  active_id <- selected_candidate %||% candidates$candidate_id[[1L]]
  input_id <- ns("candidate_to_select")
  cards <- lapply(seq_len(nrow(candidates)), function(i) {
    cand <- candidates[i, , drop = FALSE]
    cid_val <- cand$candidate_id[[1L]]
    is_checked <- identical(cid_val, active_id)
    prov <- cand$provider[[1L]]
    prov_badge <- if (identical(prov, "manual")) {
      "Uploaded values (as-is)"
    } else if (identical(prov, "pubchem") && !is.null(trim_to_null(cand$pubchem_cid[[1L]]))) {
      paste0("PubChem · CID ", cand$pubchem_cid[[1L]])
    } else {
      review_provider_label(prov)
    }
    mass_val <- suppressWarnings(as.numeric(cand$monoisotopic_mass[[1L]] %||% NA_real_))
    mass_txt <- if (length(mass_val) == 1L && is.finite(mass_val)) sprintf("%.4f Da", mass_val) else "—"
    shiny::tags$label(
      class = paste("review-candidate-card", if (is_checked) "is-selected" else ""),
      shiny::div(
        class = "review-candidate-card-top",
        shiny::tags$input(
          type = "radio",
          name = input_id,
          value = cid_val,
          checked = if (is_checked) "checked" else NULL
        ),
        shiny::span(class = "review-candidate-source", prov_badge),
        if (cand$selected[[1L]] == 1L) shiny::span(class = "review-candidate-active-tag", "Active") else NULL
      ),
      shiny::strong(class = "review-candidate-name", blank_dash(cand$preferred_name[[1L]])),
      shiny::div(
        class = "review-candidate-meta",
        shiny::span(paste0("Formula: ", blank_dash(cand$molecular_formula[[1L]]))),
        shiny::span(paste0("Mass: ", mass_txt)),
        if (!is.null(trim_to_null(cand$inchikey[[1L]]))) {
          shiny::span(class = "review-mono", cand$inchikey[[1L]])
        } else NULL
      )
    )
  })
  shiny::div(
    class = "shiny-input-radiogroup review-candidate-radiogroup",
    id = input_id,
    role = "radiogroup",
    shiny::div(class = "review-candidate-prompt", "Choose chemical identity:"),
    shiny::div(class = "review-candidate-grid", cards)
  )
}

values_meaningfully_differ <- function(field_name, a, b) {
  a <- trim_to_null(a)
  b <- trim_to_null(b)
  if (is.null(a) || is.null(b)) return(FALSE)
  if (field_name %in% c("monoisotopic_mass", "molecular_weight")) {
    na <- suppressWarnings(as.numeric(a))
    nb <- suppressWarnings(as.numeric(b))
    if (is.finite(na) && is.finite(nb)) return(abs(na - nb) > 1e-3)
  }
  if (field_name %in% c("molecular_formula", "inchikey", "cas_id", "pubchem_cid")) {
    return(toupper(a) != toupper(b))
  }
  tolower(a) != tolower(b)
}

review_effective_field <- function(fields, preview_candidate, field_name) {
  f_row <- fields[fields$field_name == field_name, , drop = FALSE]
  final_val <- if (nrow(f_row)) trim_to_null(f_row$final_value[[1L]]) else NULL
  cand_val <- if (nrow(preview_candidate) && field_name %in% names(preview_candidate)) {
    trim_to_null(preview_candidate[[field_name]][[1L]])
  } else NULL
  in_val <- if (nrow(f_row)) trim_to_null(f_row$input_value[[1L]]) else NULL
  list(
    value = final_val %||% cand_val %||% in_val,
    uploaded = in_val,
    source = if (nrow(f_row)) trim_to_null(f_row$final_source[[1L]]) else NULL
  )
}

review_compact_identity_grid_ui <- function(row, fields, preview_candidate) {
  get_f <- function(name) review_effective_field(fields, preview_candidate, name)
  f_name <- get_f("preferred_name")
  f_formula <- get_f("molecular_formula")
  f_mass <- get_f("monoisotopic_mass")
  f_cas <- get_f("cas_id")
  f_cid <- get_f("pubchem_cid")
  f_class <- get_f("class")
  f_super <- get_f("superclass")
  f_ik <- get_f("inchikey")

  mass_num <- suppressWarnings(as.numeric(f_mass$value %||% NA_real_))
  mass_display <- if (length(mass_num) == 1L && is.finite(mass_num)) sprintf("%.4f Da", mass_num) else blank_dash(f_mass$value)
  class_display <- f_class$value %||% f_super$value %||% "—"
  cid_val <- f_cid$value
  cid_node <- if (!is.null(cid_val) && grepl("^[0-9]+$", cid_val)) {
    shiny::tags$a(
      href = paste0("https://pubchem.ncbi.nlm.nih.gov/compound/", cid_val),
      target = "_blank",
      rel = "noopener noreferrer",
      paste0(cid_val, " ↗")
    )
  } else {
    blank_dash(cid_val)
  }

  diff_sub <- function(field_key, item) {
    if (!values_meaningfully_differ(field_key, item$uploaded, item$value)) return(NULL)
    shiny::span(
      class = if (field_key == "preferred_name") "review-kv-sub" else "review-kv-sub conflict",
      paste0("Uploaded: ", item$uploaded)
    )
  }

  kv_cell <- function(label, value_node, sub_node = NULL, mono = FALSE, wide = FALSE) {
    shiny::div(
      class = paste(
        "review-kv-item",
        if (wide) "wide" else "",
        if (!is.null(sub_node) && grepl("conflict", paste(as.character(sub_node), collapse = ""))) "has-conflict" else ""
      ),
      shiny::span(class = "review-kv-label", label),
      shiny::strong(class = if (mono) "review-kv-value review-mono" else "review-kv-value", value_node),
      sub_node
    )
  }

  shiny::div(
    class = "review-identity-grid",
    kv_cell("Confirmed Name", blank_dash(f_name$value), diff_sub("preferred_name", f_name)),
    kv_cell("Formula", blank_dash(f_formula$value), diff_sub("molecular_formula", f_formula)),
    kv_cell("Exact Mass", mass_display, diff_sub("monoisotopic_mass", f_mass)),
    kv_cell("CAS", blank_dash(f_cas$value), diff_sub("cas_id", f_cas)),
    kv_cell("PubChem CID", cid_node, diff_sub("pubchem_cid", f_cid)),
    kv_cell("Chemical Class", class_display),
    kv_cell("InChIKey", blank_dash(f_ik$value), diff_sub("inchikey", f_ik), mono = TRUE, wide = TRUE)
  )
}

review_field_label <- function(fields) {
  labels <- c(
    preferred_name = "Confirmed Name",
    synonym = "Synonyms",
    cas_id = "CAS",
    pubchem_cid = "PubChem CID",
    inchikey = "InChIKey",
    canonical_smiles = "Canonical SMILES",
    isomeric_smiles = "Isomeric SMILES",
    inchi = "InChI",
    molecular_formula = "Molecular Formula",
    monoisotopic_mass = "Exact Mass",
    molecular_weight = "Molecular Weight",
    hmdb_id = "HMDB ID",
    kegg_id = "KEGG ID",
    chebi_id = "ChEBI ID",
    lipidmaps_id = "LIPID MAPS ID",
    kingdom = "Kingdom",
    superclass = "Superclass",
    class = "Class",
    subclass = "Subclass",
    direct_parent = "Direct Parent"
  )
  out <- unname(labels[fields])
  ifelse(is.na(out), fields, out)
}

review_status_label <- function(x) {
  labels <- c(pending = "Pending", needs_review = "Needs review", approved = "Approved", rejected = "Rejected")
  unname(labels[x] %||% x)
}

review_action_presentation <- function(recommendation) {
  action <- recommendation$action
  if (is.null(action) || !nzchar(action)) {
    return(list(
      tone = "warning", icon = "circle-exclamation", title = "Cannot auto-add",
      description = "This compound matches an existing committed Compound in the project. Skip or Reject.",
      button = NULL, success = NULL
    ))
  }
  switch(
    action,
    add_new = list(
      tone = "new", icon = "circle-plus", title = "New compound",
      description = "No blocking duplicate in project.",
      button = "Approve and add a new compound", success = "Approved: add new compound."
    ),
    list(
      tone = "warning", icon = "circle-exclamation", title = "Cannot auto-add",
      description = "Import only adds compounds; Skip or Reject.",
      button = NULL, success = NULL
    )
  )
}

review_field_source_choices <- function(field_name, field, candidates) {
  choices <- character()
  if (!is.null(trim_to_null(field$input_value[[1L]]))) {
    choices[["Uploaded value"]] <- "input"
  }
  if (!is.null(candidates) && nrow(candidates) && field_name %in% names(candidates)) {
    for (i in seq_len(nrow(candidates))) {
      value <- trim_to_null(candidates[[field_name]][[i]])
      if (is.null(value)) next
      selected_mark <- if (isTRUE(candidates$selected[[i]] == 1L)) "✓ " else ""
      label <- paste0(
        selected_mark, review_provider_label(candidates$provider[[i]]), " · ",
        truncate_field_display(value, 48L)
      )
      choices[[label]] <- paste0("candidate:", candidates$candidate_id[[i]])
    }
  }
  if (!is.null(trim_to_null(field$existing_value[[1L]]))) {
    suggested <- identical(field$existing_record_status[[1L]], "suggested")
    label <- paste0(
      "Project match · ", field$existing_record_id[[1L]],
      if (suggested) " (comparison)" else ""
    )
    choices[[label]] <- "project"
  }
  choices
}

review_stage_label <- function(review_status, candidate_id = NULL, final_action = NULL,
                               resolution_status = NULL) {
  action <- trim_to_null(final_action)
  if (identical(review_status, "approved")) {
    return(if (identical(action, "skip")) "Skipped" else "Final decision saved")
  }
  if (identical(review_status, "rejected")) return("Rejected")
  if (!is.null(trim_to_null(candidate_id))) return("Identity confirmed, waiting for a final decision")
  if (!is.null(resolution_status) && resolution_status %in% c("ambiguous", "conflict")) return("Candidate not selected")
  if (identical(resolution_status, "not_found")) return("Not found, needs manual handling")
  "In review"
}
