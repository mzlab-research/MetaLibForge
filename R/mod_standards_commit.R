mod_standards_commit_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "standards-commit-page", shiny::uiOutput(ns("workspace")))
}

mod_standards_commit_server <- function(id, current_project, current_batch_id,
                                        on_committed = NULL, on_continue_raw_files = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    refresh <- shiny::reactiveVal(0L)

    context <- shiny::reactive({
      refresh()
      project <- current_project()
      batch_id <- current_batch_id()
      if (is.null(project) || is.null(batch_id) || !nzchar(batch_id)) return(NULL)
      list(project = project, batch_id = batch_id)
    })

    preflight <- shiny::reactive({
      value <- context()
      if (is.null(value)) return(NULL)
      tryCatch(
        get_standard_commit(value$project$root, value$batch_id),
        error = function(e) list(load_error = conditionMessage(e))
      )
    })

    bump <- function() refresh(refresh() + 1L)
    show_error <- function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = 10)

    output$workspace <- shiny::renderUI({
      value <- context()
      if (is.null(value)) return(standards_no_batch_ui("Open a compound import batch first."))
      result <- preflight()
      if (!is.null(result$load_error)) {
        return(shiny::div(class = "inline-alert danger", shiny::icon("triangle-exclamation"), result$load_error))
      }

      committed <- identical(result$batch$status[[1L]], "committed")
      summary <- result$summary
      shiny::tagList(
        shiny::div(
          class = paste("commit-status-banner", if (committed) "committed" else if (result$eligible) "ready" else "blocked"),
          shiny::div(
            shiny::icon(if (committed) "circle-check" else if (result$eligible) "database" else "circle-exclamation"),
            shiny::div(
              shiny::strong(if (committed) "This batch is already committed" else if (result$eligible) "Pre-check passed" else "Pre-check has not passed yet"),
              shiny::p(if (committed) {
                paste0("Committed at: ", result$batch$committed_at[[1L]], "; committed by: ", result$batch$committed_by[[1L]] %||% "user", ". The table below is the read-only committed ID receipt.")
              } else if (result$eligible) {
                "Commit runs in one SQLite transaction; if any record fails, compounds, audit events, and ID sequences roll back together."
              } else {
                "Return to Review & Deduplicate or Projects method settings to resolve the blocking issues below, then refresh the pre-check."
              })
            )
          ),
          shiny::div(
            class = "commit-status-actions",
            shiny::actionButton(ns("refresh_preflight"), "Refresh pre-check", class = "btn-outline-secondary btn-sm", icon = shiny::icon("rotate")),
            if (!committed) {
              shiny::actionButton(
                ns("open_commit_confirmation"), "Commit batch", class = "btn-primary btn-sm",
                icon = shiny::icon("database"), disabled = if (!result$eligible) "disabled" else NULL
              )
            } else if (is.function(on_continue_raw_files)) {
              shiny::actionButton(ns("continue_to_raw_files"), "Continue to Raw Files", class = "btn-success btn-sm", icon = shiny::icon("arrow-right"))
            } else NULL
          )
        ),
        if (result$requires_lock_confirmation && !committed) shiny::div(
          class = "commit-lock-warning",
          shiny::icon("lock"),
          shiny::div(
            shiny::strong("The first commit will permanently lock the current LC–MS method"),
            shiny::p("You can still add compounds after commit, but column, mobile phase, gradient, acquisition mode, and MS parameters cannot change. To change the method, copy the Project.")
          )
        ) else NULL,
        bslib::layout_columns(
          col_widths = c(4, 4, 4),
          standard_mini_metric("New compounds", summary$new_compounds, "atom", "success"),
          standard_mini_metric("Skip / Reject", summary$skipped + summary$rejected, "forward", "warning"),
          standard_mini_metric("Excluded", summary$excluded, "eye-slash", "neutral")
        ),
        if (!committed) {
          if (nrow(result$issues) == 0L && nrow(result$warnings) == 0L) {
            shiny::div(
              class = "inline-alert success",
              shiny::icon("circle-check"),
              "No blocking issues or warnings found — click Commit batch above to save these compounds into the project."
            )
          } else {
            bslib::layout_columns(
              col_widths = if (nrow(result$issues) > 0L && nrow(result$warnings) > 0L) c(6, 6) else 12,
              if (nrow(result$issues) > 0L) bslib::card(
                bslib::card_header(paste0("Blocking issues (", nrow(result$issues), ")")),
                bslib::card_body(DT::dataTableOutput(ns("commit_issues_dt")))
              ) else NULL,
              if (nrow(result$warnings) > 0L) bslib::card(
                bslib::card_header(paste0("Non-blocking notices (", nrow(result$warnings), ")")),
                bslib::card_body(DT::dataTableOutput(ns("commit_warnings_dt")))
              ) else NULL
            )
          }
        } else bslib::card(
          bslib::card_header("Commit results"),
          bslib::card_body(DT::dataTableOutput(ns("commit_results_dt")))
        )
      )
    })

    commit_issue_table <- function(issues, empty_message) {
      if (!nrow(issues)) {
        return(DT::datatable(data.frame(Status = empty_message), rownames = FALSE, options = list(dom = "t")))
      }
      view <- issues[, c("scope", "row_number", "import_row_id", "code", "message"), drop = FALSE]
      names(view) <- c("Scope", "Row", "Import Row", "Code", "Message")
      DT::datatable(
        view, rownames = FALSE, filter = "top", class = "compact stripe hover",
        options = list(pageLength = 8, scrollX = TRUE, autoWidth = TRUE)
      )
    }

    output$commit_issues_dt <- DT::renderDT({
      result <- preflight()
      shiny::req(!is.null(result), is.null(result$load_error))
      commit_issue_table(result$issues, "No blocking issues.")
    }, server = FALSE)

    output$commit_warnings_dt <- DT::renderDT({
      result <- preflight()
      shiny::req(!is.null(result), is.null(result$load_error))
      commit_issue_table(result$warnings, "No non-blocking notices.")
    }, server = FALSE)

    output$commit_results_dt <- DT::renderDT({
      result <- preflight()
      shiny::req(!is.null(result), is.null(result$load_error))
      rows <- result$results
      if (!nrow(rows)) return(DT::datatable(data.frame(Status = "No commit results."), rownames = FALSE, options = list(dom = "t")))
      view <- rows[, c("row_number", "import_row_id", "name", "final_action", "compound_id", "committed_at"), drop = FALSE]
      names(view) <- c("Row", "Import Row", "Name", "Action", "Compound ID", "Committed at")
      DT::datatable(
        view, rownames = FALSE, filter = "top", class = "compact stripe hover",
        options = list(pageLength = 15, scrollX = TRUE, autoWidth = TRUE, order = list(list(0, "asc")))
      )
    }, server = FALSE)

    shiny::observeEvent(input$refresh_preflight, bump())
    shiny::observeEvent(input$continue_to_raw_files, {
      if (is.function(on_continue_raw_files)) on_continue_raw_files()
    })

    shiny::observeEvent(input$open_commit_confirmation, {
      result <- preflight()
      if (is.null(result) || !isTRUE(result$eligible)) {
        shiny::showNotification("Pre-check failed; resolve blocking issues first.", type = "warning")
        return()
      }
      lock_message <- if (result$requires_lock_confirmation) shiny::tagList(
        shiny::div(class = "inline-alert danger", shiny::icon("lock"), "This is the project's first commit. Critical LC–MS method fields will lock permanently after submit."),
        shiny::checkboxInput(ns("confirm_method_lock"), "I understand method lock is irreversible, and I confirm the commit", value = FALSE)
      ) else shiny::div(class = "inline-alert warning", shiny::icon("triangle-exclamation"), "This writes the whole batch of review results into the committed database; the same batch cannot be submitted again.")
      shiny::showModal(shiny::modalDialog(
        title = paste0("Confirm commit of ", result$batch$batch_id[[1L]]),
        shiny::p(paste0("Will add ", result$summary$new_compounds, " compounds.")),
        lock_message,
        easyClose = FALSE,
        footer = shiny::tagList(
          shiny::modalButton("Back to review"),
          shiny::actionButton(ns("confirm_commit"), "Confirm commit", class = "btn-danger", icon = shiny::icon("database"))
        )
      ))
    })

    shiny::observeEvent(input$confirm_commit, {
      value <- context()
      result <- preflight()
      if (is.null(value) || is.null(result) || !isTRUE(result$eligible)) return()
      confirmed_lock <- isTRUE(input$confirm_method_lock)
      if (result$requires_lock_confirmation && !confirmed_lock) {
        shiny::showNotification("Check the irreversible method-lock confirmation first.", type = "warning", duration = 7)
        return()
      }
      committed <- tryCatch(
        shiny::withProgress(message = "Committing the compound import batch", value = 0.15, {
          outcome <- commit_standard_import_batch(
            value$project$root, value$batch_id,
            confirm_method_lock = confirmed_lock, actor = "user"
          )
          shiny::incProgress(0.85, detail = "Committed records, audit events, and the commit receipt were written")
          outcome
        }),
        error = function(e) {
          show_error(e)
          NULL
        }
      )
      if (is.null(committed)) return()
      shiny::removeModal()
      bump()
      if (is.function(on_committed)) {
        tryCatch(
          on_committed(committed),
          error = function(e) shiny::showNotification(
            paste0("The batch committed, but the page failed to refresh: ", conditionMessage(e), ". Please reload the project manually."),
            type = "warning", duration = 10
          )
        )
      }
      shiny::showNotification("The batch was committed atomically; the committed database and method-lock status were refreshed.", type = "message", duration = 8)
    })

    invisible(list(preflight = preflight, refresh = bump))
  })
}
