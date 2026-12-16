mod_standards_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(
    class = "standards-page",
    shiny::uiOutput(ns("page_content"))
  )
}

mod_standards_server <- function(id, current_project, refresh_project = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    preview <- shiny::reactiveVal(NULL)
    current_batch_id <- shiny::reactiveVal(NULL)
    batch_refresh <- shiny::reactiveVal(0L)
    enrichment_refresh <- shiny::reactiveVal(0L)
    project_refresh <- shiny::reactiveVal(0L)
    last_project_root <- shiny::reactiveVal(NULL)
    last_enrichment_task_token <- shiny::reactiveVal(NULL)
    enrichment_launch <- shiny::reactiveVal(NULL)
    compounds_refresh <- shiny::reactiveVal(0L)

    enrichment_task <- shiny::ExtendedTask$new(function(project_root, batch_id, action, refresh, token) {
      promises::future_promise({
        result <- if (identical(action, "classyfire")) {
          retry_standard_classification(project_root, batch_id, refresh = refresh)
        } else {
          enrich_standard_import_batch(project_root, batch_id, retry = action, refresh = refresh)
        }
        list(token = token, result = result, action = action)
      }, seed = TRUE)
    })

    project <- shiny::reactive({
      project_refresh()
      value <- current_project()
      if (is.null(value)) NULL else project_snapshot(value$root)
    })

    mod_standards_review_server(
      "review_module", project, shiny::reactive(current_batch_id()),
      active_step = shiny::reactive(input$standards_steps),
      on_continue_commit = function() bslib::nav_select("standards_steps", "commit", session = session)
    )
    mod_standards_commit_server(
      "commit_module", project, shiny::reactive(current_batch_id()),
      on_committed = function(result) {
        project_refresh(project_refresh() + 1L)
        batch_refresh(batch_refresh() + 1L)
        compounds_refresh(compounds_refresh() + 1L)
        if (is.function(refresh_project)) refresh_project()
      },
      on_continue_raw_files = function() {
        bslib::nav_select("main_navigation", "Raw Files", session = session$rootScope())
      }
    )

    show_error <- function(e) {
      shiny::showNotification(conditionMessage(e), type = "error", duration = 9)
    }

    batches <- shiny::reactive({
      batch_refresh()
      snapshot <- project()
      if (is.null(snapshot)) return(data.frame())
      list_standard_import_batches(snapshot$root)
    })

    current_batch <- shiny::reactive({
      batch_refresh()
      snapshot <- project()
      batch_id <- current_batch_id()
      if (is.null(snapshot) || is.null(batch_id) || !nzchar(batch_id)) return(NULL)
      tryCatch(get_standard_import_batch(snapshot$root, batch_id), error = function(e) NULL)
    })

    current_enrichment <- shiny::reactive({
      enrichment_refresh()
      batch_refresh()
      snapshot <- project()
      batch_id <- current_batch_id()
      if (is.null(snapshot) || is.null(batch_id) || !nzchar(batch_id)) return(NULL)
      tryCatch(get_standard_enrichment(snapshot$root, batch_id), error = function(e) NULL)
    })

    selected_enrichment_row <- shiny::reactive({
      result <- current_enrichment()
      selected <- input$enrichment_rows_dt_rows_selected
      if (is.null(result) || !nrow(result$rows)) return(NULL)
      rows <- result$rows[result$rows$validation_disposition == "included", , drop = FALSE]
      if (!length(selected) || selected[[1L]] > nrow(rows)) return(NULL)
      rows[selected[[1L]], , drop = FALSE]
    })

    visible_validation_issues <- shiny::reactive({
      result <- current_batch()
      if (is.null(result) || !nrow(result$issues)) return(result$issues %||% data.frame())
      issues <- result$issues
      filter_value <- input$issue_filter %||% "all"
      if (identical(filter_value, "errors")) return(issues[issues$severity == "error", , drop = FALSE])
      if (!identical(filter_value, "all")) return(issues[issues$issue_code == filter_value, , drop = FALSE])
      issues
    })

    selected_validation_issue <- shiny::reactive({
      issues <- visible_validation_issues()
      selected <- input$validation_issues_dt_rows_selected
      if (!nrow(issues) || !length(selected) || selected[[1L]] > nrow(issues)) return(NULL)
      issues[selected[[1L]], , drop = FALSE]
    })

    shiny::observeEvent(current_project(), {
      value <- current_project()
      root <- if (is.null(value)) NULL else value$root
      if (identical(root, last_project_root())) return()
      last_project_root(root)
      preview(NULL)
      current_batch_id(NULL)
      batch_refresh(batch_refresh() + 1L)
      enrichment_refresh(enrichment_refresh() + 1L)
    }, ignoreInit = FALSE)

    output$page_content <- shiny::renderUI({
      snapshot <- project()
      if (is.null(snapshot)) return(standards_empty_ui(ns))
      standards_workspace_ui(ns, snapshot)
    })

    committed_compounds <- shiny::reactive({
      compounds_refresh()
      snapshot <- project()
      if (is.null(snapshot)) return(data.frame())
      list_project_compounds(snapshot$root)
    })

    output$committed_compounds_dt <- DT::renderDT({
      rows <- committed_compounds()
      view <- if (!nrow(rows)) {
        data.frame(
          compound_id = character(),
          uploaded_name = character(),
          preferred_name = character(),
          molecular_formula = character(),
          supplier = character(),
          cas_id = character(),
          amount_summary = character(),
          stringsAsFactors = FALSE
        )
      } else {
        data.frame(
          compound_id = rows$compound_id,
          uploaded_name = coalesce_uploaded_name(rows$uploaded_name, rows$preferred_name),
          preferred_name = rows$preferred_name,
          molecular_formula = rows$molecular_formula,
          supplier = rows$supplier,
          cas_id = rows$cas_id,
          amount_summary = compound_amount_summary(rows),
          stringsAsFactors = FALSE
        )
      }
      names(view) <- c("Compound ID", "Uploaded name", "Confirmed name", "Formula", "Supplier", "CAS", "Purity/concentration summary")
      DT::datatable(
        view, rownames = FALSE, selection = "single", class = "compact stripe hover",
        options = list(
          pageLength = 8, scrollX = TRUE,
          language = list(emptyTable = "No committed compounds yet.", zeroRecords = "No committed compounds yet.")
        )
      )
    }, server = FALSE)

    output$compound_editor <- shiny::renderUI({
      rows <- committed_compounds()
      selected <- input$committed_compounds_dt_rows_selected
      if (!nrow(rows) || !length(selected) || selected[[1L]] > nrow(rows)) {
        return(shiny::p(class = "text-muted", "After selecting a compound row, you can edit purchase, identity, and storage fields."))
      }
      committed_compound_editor_ui(ns, rows[selected[[1L]], , drop = FALSE])
    })

    shiny::observeEvent(input$save_compound, {
      snapshot <- project()
      rows <- committed_compounds()
      selected <- input$committed_compounds_dt_rows_selected
      if (is.null(snapshot) || !nrow(rows) || !length(selected) || selected[[1L]] > nrow(rows)) return()
      fields <- list(
        preferred_name = input$edit_preferred_name,
        molecular_formula = input$edit_molecular_formula,
        supplier = input$edit_supplier,
        cas_id = input$edit_cas_id,
        pubchem_cid = input$edit_pubchem_cid,
        inchikey = input$edit_inchikey,
        canonical_smiles = input$edit_canonical_smiles,
        hmdb_id = input$edit_hmdb_id,
        kegg_id = input$edit_kegg_id,
        chebi_id = input$edit_chebi_id,
        lipidmaps_id = input$edit_lipidmaps_id,
        purity_value = input$edit_purity_value,
        purity_unit = input$edit_purity_unit,
        standard_storage_condition = input$edit_standard_storage_condition,
        solution_name = input$edit_solution_name,
        concentration_value = input$edit_concentration_value,
        concentration_unit = input$edit_concentration_unit,
        solvent = input$edit_solvent,
        preparation_date = input$edit_preparation_date,
        solution_storage_condition = input$edit_solution_storage_condition,
        notes = input$edit_notes
      )
      tryCatch({
        update_project_compound(snapshot$root, rows$compound_id[[selected[[1L]]]], fields)
        compounds_refresh(compounds_refresh() + 1L)
        if (is.function(refresh_project)) refresh_project()
        shiny::showNotification("Compound updated.", type = "message")
      }, error = show_error)
    })

    shiny::observeEvent(input$go_projects, {
      bslib::nav_select("main_navigation", "Projects", session = session$rootScope())
    })

    output$batch_selector <- shiny::renderUI({
      available <- batches()
      if (!nrow(available)) {
        return(shiny::span(class = "text-muted small", "This project has no compound import batches yet."))
      }
      labels <- paste0(
        available$batch_id, " · ", available$name, " · ",
        standards_batch_status_label(available$status), " · ", available$source_row_count %||% 0L, " rows"
      )
      choices <- stats::setNames(available$batch_id, labels)
      shiny::div(
        class = "batch-selector-controls",
        shiny::selectInput(ns("batch_to_resume"), NULL, choices = choices, selected = current_batch_id(), width = "100%"),
        shiny::actionButton(ns("resume_batch"), "Open batch", class = "btn-outline-primary", icon = shiny::icon("arrow-rotate-left"))
      )
    })

    shiny::observeEvent(input$resume_batch, {
      if (is.null(input$batch_to_resume) || !nzchar(input$batch_to_resume)) return()
      current_batch_id(input$batch_to_resume)
      preview(NULL)
      shiny::showNotification(paste0("Opened batch ", input$batch_to_resume, "."), type = "message")
    })

    output$current_batch_context <- shiny::renderUI({
      batch <- current_batch()
      if (is.null(batch)) {
        return(shiny::span(class = "standard-context-value muted", "No batch selected"))
      }
      row <- batch$batch
      shiny::span(
        class = "standard-context-value",
        paste0(row$batch_id[[1L]], " · ", row$name[[1L]], " · ", standards_batch_status_label(row$status[[1L]]))
      )
    })

    output$cancel_batch_ui <- shiny::renderUI({
      batch <- current_batch()
      if (is.null(batch) || batch$batch$status[[1L]] %in% c("committed", "cancelled")) return(NULL)
      shiny::actionButton(ns("cancel_batch"), "Cancel batch", class = "btn-outline-danger btn-sm", icon = shiny::icon("ban"))
    })

    shiny::observeEvent(input$cancel_batch, {
      batch <- current_batch()
      if (is.null(batch)) return()
      shiny::showModal(shiny::modalDialog(
        title = "Cancel import batch",
        paste0("Cancel ", batch$batch$batch_id[[1L]], "? Staging records stay read-only and do not affect any committed compound."),
        footer = shiny::tagList(
          shiny::modalButton("Back"),
          shiny::actionButton(ns("confirm_cancel_batch"), "Confirm cancel", class = "btn-danger")
        )
      ))
    })

    shiny::observeEvent(input$confirm_cancel_batch, {
      batch <- current_batch()
      if (is.null(batch)) return()
      tryCatch({
        cancel_standard_import_batch(project()$root, batch$batch$batch_id[[1L]])
        shiny::removeModal()
        batch_refresh(batch_refresh() + 1L)
        current_batch_id(NULL)
        shiny::showNotification("The batch was cancelled; the committed database is unchanged.", type = "message")
      }, error = show_error)
    })

    output$download_template <- shiny::downloadHandler(
      filename = function() "standards_upload_template.xlsx",
      content = function(file) {
        source <- file.path(getOption("mlb.app_root"), "inst", "templates", "standards_upload_template.xlsx")
        if (!file.copy(source, file, overwrite = TRUE)) stop("Cannot generate the template download.", call. = FALSE)
      }
    )

    output$download_demo <- shiny::downloadHandler(
      filename = function() "mix_c_10_compounds.xlsx",
      content = function(file) {
        source <- file.path(getOption("mlb.app_root"), "demo", "mix_c_10", "mix_c_10_compounds.xlsx")
        if (!file.copy(source, file, overwrite = TRUE)) stop("Cannot generate the Demo download.", call. = FALSE)
      }
    )

    shiny::observeEvent(input$standards_file, {
      snapshot <- project()
      upload <- input$standards_file
      if (is.null(snapshot) || is.null(upload)) return()
      tryCatch({
        parsed <- preview_standard_upload(snapshot$root, upload$datapath, upload$name)
        preview(parsed)
      }, error = show_error)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$preview_upload, {
      snapshot <- project()
      upload <- input$standards_file
      if (is.null(snapshot) || is.null(upload)) {
        shiny::showNotification("Select a compound-list file first.", type = "warning")
        return()
      }
      tryCatch({
        parsed <- preview_standard_upload(snapshot$root, upload$datapath, upload$name)
        preview(parsed)
        shiny::showNotification("File parsed; check the preview, then confirm creating the batch.", type = "message")
      }, error = show_error)
    })

    output$upload_preview <- shiny::renderUI({
      parsed <- preview()
      if (is.null(parsed)) return(standards_preview_empty_ui())
      missing_required <- intersect("name", parsed$missing_columns)
      shiny::tagList(
        bslib::layout_columns(
          col_widths = c(3, 3, 3, 3),
          standard_mini_metric("Data rows", parsed$row_count, "list-ol", "neutral"),
          standard_mini_metric("Detected columns", parsed$column_count, "table-columns", "neutral"),
          standard_mini_metric("Unrecognized columns", length(parsed$unknown_columns), "circle-question", if (length(parsed$unknown_columns)) "warning" else "success"),
          standard_mini_metric("Previous same file", nrow(parsed$previous_imports), "copy", if (nrow(parsed$previous_imports)) "warning" else "success")
        ),
        shiny::div(
          class = "file-facts",
          shiny::div(shiny::span("SHA-256"), shiny::code(parsed$checksum_sha256)),
          shiny::div(shiny::span("Sheet"), shiny::strong(if (is.na(parsed$sheet_name)) "Not applicable" else parsed$sheet_name)),
          shiny::div(shiny::span("File size"), shiny::strong(format_file_size(parsed$file_size_bytes)))
        ),
        if (length(missing_required)) shiny::div(class = "inline-alert danger", shiny::icon("triangle-exclamation"), "Missing required column name; cannot create the batch.") else NULL,
        if (length(parsed$unknown_columns)) shiny::div(class = "inline-alert warning", shiny::icon("circle-exclamation"), paste0("Unrecognized columns: ", paste(parsed$unknown_columns, collapse = ", "), ". Original contents are kept but will not map to committed fields.")) else NULL,
        if (nrow(parsed$previous_imports)) shiny::div(class = "inline-alert warning", shiny::icon("copy"), paste0("The same file was previously imported ", nrow(parsed$previous_imports), " times; you can still create a new batch, but confirm this is not accidental.")) else NULL,
        shiny::h5("First 20 rows preview"),
        shiny::div(class = "standards-table-scroll", shiny::tableOutput(ns("preview_table"))),
        shiny::actionButton(
          ns("confirm_import"), "Import & Validate batch", class = "btn-primary",
          icon = shiny::icon("database"), disabled = if (length(missing_required)) "disabled" else NULL
        )
      )
    })

    output$preview_table <- shiny::renderTable({
      parsed <- preview()
      shiny::req(parsed)
      utils::head(parsed$raw_data, 20L)
    }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "xs", na = "")

    shiny::observeEvent(input$confirm_import, {
      snapshot <- project()
      parsed <- preview()
      upload <- input$standards_file
      if (is.null(snapshot) || is.null(parsed) || is.null(upload)) return()
      if ("name" %in% parsed$missing_columns) {
        shiny::showNotification("Missing required column name; cannot create the batch.", type = "error")
        return()
      }
      tryCatch({
        created <- create_standard_import_batch(
          snapshot$root,
          upload$datapath,
          source_file_name = upload$name,
          batch_name = input$batch_name,
          import_mode = "new"
        )
        batch_id <- created$batch$batch_id[[1L]]
        summary <- validate_standard_import_batch(snapshot$root, batch_id)
        current_batch_id(batch_id)
        preview(NULL)
        batch_refresh(batch_refresh() + 1L)
        shiny::showNotification(
          paste0(
            "The batch was persisted to project staging; validation finished: ",
            summary$errors, " error rows, ", summary$warnings, " warning rows."
          ),
          type = if (summary$errors) "warning" else "message",
          duration = 7
        )
      }, error = show_error)
    })

    output$persisted_batch_summary <- shiny::renderUI({
      result <- current_batch()
      if (is.null(result)) return(standards_no_batch_ui("Create or open a batch first."))
      batch <- result$batch
      shiny::tagList(
        bslib::layout_columns(
          col_widths = c(2, 2, 2, 2, 2),
          standard_mini_metric("Included", sum(result$rows$validation_disposition == "included"), "list", "neutral"),
          standard_mini_metric("Valid", sum(result$rows$validation_disposition == "included" & result$rows$validation_status == "valid"), "circle-check", "success"),
          standard_mini_metric("Warnings", sum(result$rows$validation_disposition == "included" & result$rows$validation_status == "warning"), "triangle-exclamation", "warning"),
          standard_mini_metric("Errors", sum(result$rows$validation_disposition == "included" & result$rows$validation_status == "error"), "circle-xmark", "danger"),
          standard_mini_metric("Excluded", sum(result$rows$validation_disposition == "excluded"), "eye-slash", "neutral")
        ),
        shiny::div(
          class = "validate-toolbar",
          shiny::div(
            shiny::strong(batch$batch_id[[1L]], " · ", batch$name[[1L]]),
            shiny::div(class = "text-muted small", paste0(batch$source_file_name[[1L]], " · ", batch$source_row_count[[1L]], " rows"))
          ),
          shiny::actionButton(ns("run_validation"), "Re-run validation", class = "btn-outline-secondary btn-sm", icon = shiny::icon("rotate"), disabled = if (batch$status[[1L]] == "cancelled") "disabled" else NULL)
        )
      )
    })

    shiny::observeEvent(input$run_validation, {
      snapshot <- project()
      batch <- current_batch()
      if (is.null(snapshot) || is.null(batch)) return()
      tryCatch({
        summary <- validate_standard_import_batch(snapshot$root, batch$batch$batch_id[[1L]])
        batch_refresh(batch_refresh() + 1L)
        current_batch_id(batch$batch$batch_id[[1L]])
        shiny::showNotification(
          paste0("Validation finished: ", summary$errors, " error rows, ", summary$warnings, " warning rows."),
          type = if (summary$errors) "warning" else "message", duration = 7
        )
      }, error = show_error)
    })

    output$validation_results <- shiny::renderUI({
      result <- current_batch()
      if (is.null(result)) return(NULL)
      if (is.na(result$batch$validated_at[[1L]]) || !nzchar(result$batch$validated_at[[1L]] %||% "")) {
        return(shiny::div(class = "validation-empty", shiny::icon("clipboard-check"), shiny::h4("Validation has not run"), shiny::p("Validation reads staging data only and does not write committed Compound or Standard records.")))
      }
      has_errors <- any(result$issues$severity == "error")
      shiny::tagList(
        shiny::div(
          class = paste("validation-routing-banner", if (has_errors) "blocked" else "ready"),
          shiny::div(
            shiny::icon(if (has_errors) "circle-exclamation" else "circle-check"),
            shiny::div(
              shiny::strong(if (has_errors) "Fix Errors first" else "Ready for metadata enrichment"),
              shiny::p(if (has_errors) "Errors must be fixed or the row excluded; Warnings show a suggested stage but do not block continuing." else "There are no Errors. Name-only warnings are handled in Enrich; salt forms and duplicate records are handled in Review & Deduplicate; other optional Warnings can still be fixed in Validate.")
            )
          ),
          shiny::div(
            class = "validation-routing-actions",
            if (has_errors) shiny::actionButton(ns("show_only_errors"), "Errors only", class = "btn-outline-danger btn-sm", icon = shiny::icon("filter")) else NULL,
            shiny::actionButton(ns("continue_to_enrich"), "Continue to Enrich", class = "btn-primary btn-sm", icon = shiny::icon("arrow-right"), disabled = if (has_errors) "disabled" else NULL)
          )
        ),
        shiny::h4("Validation issues"),
        if (!nrow(result$issues)) {
          shiny::div(class = "inline-alert success", shiny::icon("circle-check"), "No errors or warnings found — click Continue to Enrich.")
        } else {
          shiny::tagList(
            shiny::p(class = "text-muted small", "Click an issue-type card to filter; click any header (including Message) to sort. Select an issue to see guidance or apply a fix below."),
            shiny::uiOutput(ns("issue_filter_cards")),
            DT::dataTableOutput(ns("validation_issues_dt")),
            shiny::uiOutput(ns("issue_action_panel"))
          )
        },
        shiny::uiOutput(ns("excluded_records_panel")),
        shiny::tags$details(
          class = "review-advanced-details mt-3",
          shiny::tags$summary(paste0("View staging records (", nrow(result$rows), " rows)")),
          shiny::div(class = "standards-table-scroll", shiny::tableOutput(ns("validation_rows_table")))
        )
      )
    })

    output$validation_rows_table <- shiny::renderTable({
      result <- current_batch()
      shiny::req(result)
      rows <- result$rows
      rows <- rows[, c(
        "row_number", "import_row_id", "validation_disposition", "validation_status", "name",
        "molecular_formula", "cas_id", "pubchem_cid", "inchikey", "supplier"
      ), drop = FALSE]
      names(rows) <- c("Row", "Import Row", "Disposition", "Status", "Name", "Formula", "CAS", "PubChem CID", "InChIKey", "Supplier")
      utils::head(rows, 500L)
    }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "xs", na = "")

    output$issue_filter_cards <- shiny::renderUI({
      result <- current_batch()
      shiny::req(result)
      issues <- result$issues
      if (!nrow(issues)) return(NULL)
      type_counts <- sort(table(issues$issue_code), decreasing = TRUE)
      type_labels <- vapply(names(type_counts), function(code) {
        label <- standard_issue_metadata(code, "warning")$issue_type
        paste0(label, "  ", type_counts[[code]])
      }, character(1L))
      choices <- c(
        c("All" = "all"),
        stats::setNames("errors", paste0("Errors  ", sum(issues$severity == "error"))),
        stats::setNames(names(type_counts), type_labels)
      )
      selected <- input$issue_filter %||% "all"
      if (!selected %in% unname(choices)) selected <- "all"
      shiny::radioButtons(ns("issue_filter"), NULL, choices = choices, selected = selected, inline = TRUE)
    })

    output$validation_issues_dt <- DT::renderDT({
      issues <- visible_validation_issues()
      if (!nrow(issues)) return(DT::datatable(data.frame(Message = "No issues under the current filter."), options = list(dom = "t"), rownames = FALSE))
      view <- issues[, c(
        "id", "severity", "issue_type", "duplicate_group_id", "row_number", "source_record_id", "name",
        "field_name", "field_value", "message", "routed_to", "action_status"
      ), drop = FALSE]
      view$duplicate_group_id[is.na(view$duplicate_group_id)] <- ""
      view$severity <- ifelse(view$severity == "error", "Error", ifelse(view$severity == "warning", "Warning", "Info"))
      view$routed_to <- vapply(view$routed_to, standards_route_label, character(1L))
      view$action_status <- ifelse(view$action_status == "routed", "Routed", ifelse(view$action_status == "resolved", "Resolved", ifelse(view$action_status == "ignored", "Ignored", "Pending")))
      names(view) <- c("Issue ID", "Severity", "Issue Type", "Group", "Row", "Source ID", "Name", "Field", "Value", "Message", "Routed To", "Status")
      DT::datatable(
        view,
        rownames = FALSE,
        filter = "top",
        selection = "single",
        class = "compact stripe hover",
        options = list(
          pageLength = 12,
          lengthMenu = c(12, 25, 50, 100),
          scrollX = TRUE,
          autoWidth = TRUE,
          order = list(list(1, "asc"), list(2, "asc"), list(3, "asc"), list(4, "asc")),
          columnDefs = list(list(targets = 0, visible = FALSE, searchable = FALSE))
        )
      )
    }, server = FALSE)

    output$issue_action_panel <- shiny::renderUI({
      issue <- selected_validation_issue()
      if (is.null(issue)) {
        return(shiny::div(class = "issue-action-empty", shiny::icon("arrow-pointer"), "Select a validation issue to see how to handle it."))
      }
      editable <- !is.na(issue$import_row_id[[1L]]) && issue$field_name[[1L]] %in% standards_template_fields()
      group_members <- NULL
      if (!is.na(issue$duplicate_group_id[[1L]]) && nzchar(issue$duplicate_group_id[[1L]])) {
        all_issues <- current_batch()$issues
        members <- all_issues[all_issues$duplicate_group_id == issue$duplicate_group_id[[1L]], c("row_number", "source_record_id", "name"), drop = FALSE]
        members <- unique(members)
        group_members <- shiny::div(
          class = "issue-group-members",
          shiny::strong("Records in group"),
          shiny::span(paste(apply(members, 1L, function(x) paste0("Row ", x[[1L]], " · ", x[[2L]], " · ", x[[3L]])), collapse = "; "))
        )
      }
      shiny::div(
        class = "issue-action-panel",
        shiny::div(
          class = "issue-action-copy",
          shiny::div(class = "issue-action-title", shiny::strong(issue$issue_type[[1L]]), shiny::span(paste0("→ ", standards_route_label(issue$routed_to[[1L]])))),
          shiny::p(issue$guidance[[1L]]),
          group_members
        ),
        shiny::div(
          class = "issue-action-controls",
          if (editable && issue$routed_to[[1L]] == "validate") shiny::textInput(ns("issue_corrected_value"), paste0("Fix ", issue$field_name[[1L]]), value = issue$field_value[[1L]] %||% "") else NULL,
          if (editable && issue$routed_to[[1L]] == "validate") shiny::actionButton(ns("save_issue_correction"), "Save and re-validate", class = "btn-primary btn-sm", icon = shiny::icon("floppy-disk")) else NULL,
          if (!is.na(issue$import_row_id[[1L]])) shiny::actionButton(ns("exclude_issue_row"), "Exclude this record", class = "btn-outline-danger btn-sm", icon = shiny::icon("eye-slash")) else NULL
        )
      )
    })

    output$excluded_records_panel <- shiny::renderUI({
      result <- current_batch()
      if (is.null(result)) return(NULL)
      excluded <- result$rows[result$rows$validation_disposition == "excluded", , drop = FALSE]
      if (!nrow(excluded)) return(NULL)
      labels <- paste0(excluded$import_row_id, " · Row ", excluded$row_number, " · ", excluded$name, " · ", excluded$disposition_note)
      choices <- stats::setNames(excluded$import_row_id, labels)
      shiny::div(
        class = "excluded-records-panel",
        shiny::strong(paste0("Excluded records (", nrow(excluded), ")")),
        shiny::div(
          class = "excluded-record-controls",
          shiny::selectInput(ns("excluded_row_to_restore"), NULL, choices = choices, selectize = FALSE),
          shiny::actionButton(ns("restore_excluded_row"), "Restore and re-validate", class = "btn-outline-primary btn-sm", icon = shiny::icon("rotate-left"))
        )
      )
    })

    shiny::observeEvent(input$show_only_errors, {
      shiny::updateRadioButtons(session, "issue_filter", selected = "errors")
    })

    shiny::observeEvent(input$continue_to_enrich, {
      result <- current_batch()
      if (is.null(result)) return()
      if (any(result$issues$severity == "error")) {
        shiny::showNotification("Errors remain; fix or exclude the corresponding records before continuing.", type = "error")
        return()
      }
      bslib::nav_select("standards_steps", "enrich", session = session)
      shiny::showNotification("Warnings were routed by type; metadata enrichment can start.", type = "message")
    })

    shiny::observeEvent(input$save_issue_correction, {
      issue <- selected_validation_issue()
      result <- current_batch()
      if (is.null(issue) || is.null(result)) return()
      tryCatch({
        update_standard_import_field(
          project()$root, result$batch$batch_id[[1L]], issue$import_row_id[[1L]],
          issue$field_name[[1L]], input$issue_corrected_value
        )
        validate_standard_import_batch(project()$root, result$batch$batch_id[[1L]])
        batch_refresh(batch_refresh() + 1L)
        shiny::showNotification("Field saved and re-validated.", type = "message")
      }, error = show_error)
    })

    shiny::observeEvent(input$exclude_issue_row, {
      issue <- selected_validation_issue()
      if (is.null(issue) || is.na(issue$import_row_id[[1L]])) return()
      shiny::showModal(shiny::modalDialog(
        title = paste0("Exclude ", issue$import_row_id[[1L]]),
        shiny::p("This record stays in the staging batch but will not go to enrichment, review, or commit. It can be restored later."),
        shiny::textAreaInput(ns("exclude_reason"), "Exclusion reason *", rows = 3, placeholder = "e.g. duplicate source row, invalid compound record"),
        footer = shiny::tagList(shiny::modalButton("Back"), shiny::actionButton(ns("confirm_exclude_issue_row"), "Confirm exclude", class = "btn-danger"))
      ))
    })

    shiny::observeEvent(input$confirm_exclude_issue_row, {
      issue <- selected_validation_issue()
      result <- current_batch()
      if (is.null(issue) || is.null(result)) return()
      tryCatch({
        set_standard_import_row_disposition(
          project()$root, result$batch$batch_id[[1L]], issue$import_row_id[[1L]],
          "excluded", input$exclude_reason
        )
        validate_standard_import_batch(project()$root, result$batch$batch_id[[1L]])
        shiny::removeModal()
        batch_refresh(batch_refresh() + 1L)
        shiny::showNotification("The record was soft-excluded and re-validated.", type = "message")
      }, error = show_error)
    })

    shiny::observeEvent(input$restore_excluded_row, {
      result <- current_batch()
      if (is.null(result) || is.null(input$excluded_row_to_restore)) return()
      tryCatch({
        set_standard_import_row_disposition(
          project()$root, result$batch$batch_id[[1L]], input$excluded_row_to_restore,
          "included", "User restored from the Import & Validate page"
        )
        validate_standard_import_batch(project()$root, result$batch$batch_id[[1L]])
        batch_refresh(batch_refresh() + 1L)
        shiny::showNotification("Record restored and re-validated.", type = "message")
      }, error = show_error)
    })

    output$enrichment_workspace <- shiny::renderUI({
      result <- current_batch()
      if (is.null(result)) return(standards_no_batch_ui("Create or open a batch first."))
      eligibility <- enrichment_eligibility(project()$root, result$batch$batch_id[[1L]])
      enrichment <- current_enrichment()
      summary <- enrichment$summary
      if (is.null(summary)) summary <- list(total = sum(result$rows$validation_disposition == "included"), complete = 0L, ambiguous = 0L, conflicts = 0L, not_found = 0L, failed = 0L, classification_pending = 0L, classification_failed = 0L)
      task_running <- identical(enrichment_task$status(), "running")
      shiny::tagList(
        shiny::div(
          class = paste("validation-routing-banner", if (eligibility$eligible) "ready" else "blocked"),
          shiny::div(
            shiny::icon(if (eligibility$eligible) "wand-magic-sparkles" else "circle-exclamation"),
            shiny::div(
              shiny::strong(if (task_running) "Metadata enrichment is running" else if (eligibility$eligible) "Metadata enrichment can be started or resumed" else "This batch cannot start enrichment"),
              shiny::p(if (eligibility$eligible) "Queries run in order Existing ID → InChIKey → PubChem CID → SMILES → CAS → name/synonyms. Multiple candidates are never auto-selected as the first hit." else paste(eligibility$reasons, collapse = " "))
            )
          ),
          shiny::div(
            class = "validation-routing-actions",
            shiny::actionButton(ns("start_enrichment"), if (task_running) "Enrichment running…" else "Start / resume enrichment", class = "btn-primary btn-sm", icon = shiny::icon(if (task_running) "spinner" else "play"), disabled = if (!eligibility$eligible || task_running) "disabled" else NULL),
            shiny::actionButton(ns("retry_enrichment_failures"), "Retry failed / not found", class = "btn-outline-primary btn-sm", icon = shiny::icon("rotate"), disabled = if (!eligibility$eligible || task_running || (summary$failed + summary$not_found) == 0L) "disabled" else NULL),
            shiny::actionButton(ns("retry_classyfire"), "Retry ClassyFire only", class = "btn-outline-primary btn-sm", icon = shiny::icon("tags"), disabled = if (!eligibility$eligible || task_running || (summary$classification_failed + summary$classification_pending) == 0L) "disabled" else NULL),
            shiny::actionButton(
              ns("continue_to_review"), "Continue to Review",
              class = if (!task_running && (summary$complete + summary$ambiguous + summary$conflicts + summary$not_found) > 0L) "btn-success btn-sm" else "btn-outline-secondary btn-sm",
              icon = shiny::icon("arrow-right")
            )
          )
        ),
        shiny::uiOutput(ns("enrichment_progress_panel")),
        bslib::layout_columns(
          col_widths = c(2, 2, 2, 2, 2, 2),
          standard_mini_metric("Total", summary$total, "list", "neutral"),
          standard_mini_metric("Resolved", summary$complete, "circle-check", "success"),
          standard_mini_metric("Ambiguous", summary$ambiguous, "code-branch", "warning"),
          standard_mini_metric("Conflicts", summary$conflicts, "triangle-exclamation", "danger"),
          standard_mini_metric("Not found", summary$not_found, "magnifying-glass-minus", "warning"),
          standard_mini_metric("Failed", summary$failed, "plug-circle-xmark", "danger")
        ),
        shiny::div(
          class = "inline-alert",
          shiny::icon("tags"),
          paste0("ClassyFire: ", summary$classification_pending, " pending · ", summary$classification_failed, " failed. Classification failure does not block chemical identity from entering review.")
        ),
        shiny::div(
          class = "inline-alert enrichment-review-guidance",
          shiny::icon("code-branch"),
          shiny::div(
            shiny::strong("Where are multiple Candidates handled?"),
            shiny::span(" Enrich only searches, caches, and displays candidates; candidate selection, field confirmation, and two-level duplicate checks happen in Review & Deduplicate. This page never auto-selects the first hit.")
          )
        ),
        shiny::p(class = "text-muted small", "Click a header to sort; use the boxes above each column to filter. Selecting a row shows all candidates and field sources below. Raw API responses are stored in this Project's cache directory."),
        DT::dataTableOutput(ns("enrichment_rows_dt")),
        shiny::uiOutput(ns("enrichment_candidate_detail"))
      )
    })

    run_enrichment_from_ui <- function(action, refresh) {
      snapshot <- project()
      batch <- current_batch()
      if (is.null(snapshot) || is.null(batch)) return()
      task_status <- enrichment_task$status()
      progress <- tryCatch(
        get_standard_enrichment_progress(snapshot$root, batch$batch$batch_id[[1L]]),
        error = function(e) NULL
      )
      heartbeat_value <- if (is.null(progress) || !nrow(progress)) NA_character_ else progress$enrichment_heartbeat_at[[1L]]
      heartbeat_age <- enrichment_heartbeat_age(heartbeat_value)
      persisted_running <- !is.null(progress) && identical(progress$enrichment_progress_status[[1L]], "running") && is.finite(heartbeat_age) && heartbeat_age < 120
      if (identical(task_status, "running") || persisted_running) {
        shiny::showNotification("An enrichment task is already running for this batch; watch the progress bar. The same task is not queued twice.", type = "warning", duration = 7)
        return()
      }
      token <- paste(utc_now(), runif(1L), sep = "-")
      enrichment <- current_enrichment()
      included <- if (is.null(enrichment)) data.frame() else
        enrichment$rows[enrichment$rows$validation_disposition == "included", , drop = FALSE]
      expected_total <- if (!nrow(included)) 0L else if (identical(action, "classyfire")) {
        sum(included$classification_status %in% c("pending", "failed"), na.rm = TRUE)
      } else if (identical(action, "failed")) {
        sum(included$enrichment_status == "failed" | included$resolution_status == "not_found", na.rm = TRUE)
      } else {
        sum(included$enrichment_status != "complete", na.rm = TRUE)
      }
      enrichment_launch(list(
        token = token, action = action, total = as.integer(expected_total),
        started_at = utc_now()
      ))
      enrichment_task$invoke(snapshot$root, batch$batch$batch_id[[1L]], action, refresh, token)
      shiny::showNotification("The task started in the background; the progress bar shows the current record and last activity time.", type = "message", duration = 6)
    }

    shiny::observeEvent(input$start_enrichment, run_enrichment_from_ui("pending", FALSE))
    shiny::observeEvent(input$retry_enrichment_failures, run_enrichment_from_ui("failed", TRUE))
    shiny::observeEvent(input$retry_classyfire, run_enrichment_from_ui("classyfire", TRUE))
    shiny::observeEvent(input$continue_to_review, {
      bslib::nav_select("standards_steps", "review", session = session)
    })

    shiny::observe({
      status <- enrichment_task$status()
      if (identical(status, "success")) {
        completed <- enrichment_task$result()
        if (!identical(last_enrichment_task_token(), completed$token)) {
          last_enrichment_task_token(completed$token)
          enrichment_launch(NULL)
          batch_refresh(batch_refresh() + 1L)
          enrichment_refresh(enrichment_refresh() + 1L)
          message <- if (completed$action == "classyfire") "ClassyFire retry finished." else "Enrichment finished; check multiple candidates, conflicts, and classification status."
          shiny::showNotification(message, type = "message", duration = 8)
        }
      } else if (identical(status, "error")) {
        tryCatch(enrichment_task$result(), error = show_error)
        enrichment_launch(NULL)
      }
    })

    output$enrichment_progress_panel <- shiny::renderUI({
      shiny::invalidateLater(800, session)
      snapshot <- project()
      batch <- current_batch()
      if (is.null(snapshot) || is.null(batch)) return(NULL)
      progress <- tryCatch(
        get_standard_enrichment_progress(snapshot$root, batch$batch$batch_id[[1L]]),
        error = function(e) NULL
      )
      task_status <- enrichment_task$status()
      launch <- enrichment_launch()
      if (is.null(progress) || !nrow(progress)) {
        if (!identical(task_status, "running") || is.null(launch)) return(NULL)
        progress <- data.frame(
          enrichment_progress_status = "idle",
          enrichment_task_type = if (identical(launch$action, "classyfire")) "classyfire" else "identity",
          enrichment_total_rows = 0L, enrichment_completed_rows = 0L,
          enrichment_current_import_row_id = NA_character_, enrichment_current_name = NA_character_,
          enrichment_progress_message = "Waiting for the background task to initialize.", enrichment_heartbeat_at = NA_character_,
          stringsAsFactors = FALSE
        )
      }
      status <- progress$enrichment_progress_status[[1L]]
      persisted_running <- identical(status, "running")
      task_starting <- identical(task_status, "running") && !persisted_running
      if (identical(task_status, "running") && !persisted_running) status <- "running"
      total <- as.integer(progress$enrichment_total_rows[[1L]] %||% 0L)
      completed <- as.integer(progress$enrichment_completed_rows[[1L]] %||% 0L)
      if (task_starting && !is.null(launch)) {
        total <- launch$total %||% 0L
        completed <- 0L
      }
      percent <- if (total > 0L) min(100, round(completed / total * 100)) else if (status == "complete") 100 else 0
      heartbeat <- progress$enrichment_heartbeat_at[[1L]]
      heartbeat_age <- enrichment_heartbeat_age(heartbeat)
      stale <- identical(status, "running") && is.finite(heartbeat_age) && heartbeat_age >= 120
      slow <- identical(status, "running") && is.finite(heartbeat_age) && heartbeat_age >= 45 && heartbeat_age < 120
      task_label <- if (identical(progress$enrichment_task_type[[1L]], "classyfire")) "ClassyFire classification" else "Metabolite identity enrichment"
      title <- switch(
        status,
        running = if (stale) paste0(task_label, "May have stalled") else paste0(task_label, "Running"),
        complete = paste0(task_label, "Completed"),
        failed = paste0(task_label, "Run failed"),
        "Enrichment has not started"
      )
      detail <- progress$enrichment_progress_message[[1L]] %||% "Waiting for task status."
      activity <- if (!is.na(heartbeat) && nzchar(heartbeat)) {
        if (is.finite(heartbeat_age)) paste0("Last activity: ", round(heartbeat_age), "s ago · ", heartbeat) else paste0("Last activity: ", heartbeat)
      } else {
        "No activity yet"
      }
      status_note <- if (task_starting) {
        paste0("The background task was submitted and is preparing the first record; this run will process ", total, ".")
      } else if (stale) {
        'No progress for over 120 seconds; the background task may have stalled. If the status stays unchanged, reload the app and click "Start / resume enrichment". Only unfinished records will be processed.'
      } else if (slow) {
        "The current API request is slow, but the app is still waiting for this record; progress will continue after it returns."
      } else if (identical(status, "running")) {
        paste0("Current: ", progress$enrichment_current_import_row_id[[1L]] %||% "Preparing", " · ", progress$enrichment_current_name[[1L]] %||% "Waiting for query")
      } else {
        detail
      }
      starting <- identical(status, "running") && completed == 0L
      shiny::div(
        class = paste("enrichment-progress-card", status, if (stale) "stale" else "", if (starting) "starting" else ""),
        shiny::div(
          class = "enrichment-progress-heading",
          shiny::div(shiny::icon(if (status == "running" && !stale) "spinner" else if (status == "complete") "circle-check" else if (status == "failed" || stale) "triangle-exclamation" else "clock"), shiny::strong(title)),
          shiny::span(paste0(completed, " / ", total, " · ", percent, "%"))
        ),
        shiny::div(
          class = "enrichment-progress-track",
          role = "progressbar", `aria-valuemin` = "0", `aria-valuemax` = "100", `aria-valuenow` = percent,
          shiny::div(class = "enrichment-progress-fill", style = paste0("width:", if (starting) 14 else percent, "%"))
        ),
        shiny::div(class = "enrichment-progress-copy", shiny::span(status_note), shiny::tags$small(activity))
      )
    })

    output$enrichment_rows_dt <- DT::renderDT({
      result <- current_enrichment()
      if (is.null(result) || !nrow(result$rows)) {
        return(DT::datatable(data.frame(Message = "This batch has no enrichment records to show."), options = list(dom = "t"), rownames = FALSE))
      }
      rows <- result$rows
      rows <- rows[rows$validation_disposition == "included", , drop = FALSE]
      view <- data.frame(
        Row = rows$row_number,
        `Uploaded Name` = rows$name,
        `Query By` = ifelse(is.na(rows$enrichment_query_type) | !nzchar(rows$enrichment_query_type), "—", rows$enrichment_query_type),
        Provider = ifelse(is.na(rows$enrichment_provider) | !nzchar(rows$enrichment_provider), "—", rows$enrichment_provider),
        Candidates = rows$candidate_count,
        Status = rows$resolution_status,
        `Matched Name` = ifelse(is.na(rows$resolved_name) | !nzchar(rows$resolved_name), "—", rows$resolved_name),
        Formula = ifelse(is.na(rows$molecular_formula) | !nzchar(rows$molecular_formula), "—", rows$molecular_formula),
        Class = ifelse(is.na(rows$class) | !nzchar(rows$class), "—", rows$class),
        check.names = FALSE,
        stringsAsFactors = FALSE
      )
      DT::datatable(
        view, rownames = FALSE, filter = "top", selection = "single", class = "compact stripe hover",
        options = list(pageLength = 12, lengthMenu = c(12, 25, 50, 100), scrollX = TRUE, autoWidth = FALSE,
                       order = list(list(0, "asc")))
      )
    }, server = FALSE)

    output$enrichment_candidate_detail <- shiny::renderUI({
      row <- selected_enrichment_row()
      enrichment <- current_enrichment()
      if (is.null(row) || is.null(enrichment)) {
        return(shiny::div(class = "issue-action-empty", shiny::icon("arrow-pointer"), "Select a record above to inspect retrieved candidates."))
      }
      candidates <- enrichment$candidates[enrichment$candidates$import_row_id == row$import_row_id[[1L]], , drop = FALSE]
      provenance <- enrichment$provenance[enrichment$provenance$import_row_id == row$import_row_id[[1L]], , drop = FALSE]
      bslib::card(
        class = "mt-2",
        bslib::card_header(paste0("Candidates · ", row$name[[1L]], " (", nrow(candidates), " found)")),
        bslib::card_body(
          if (!nrow(candidates)) {
            shiny::div(class = "inline-alert warning", 'No online candidates found; you can retry failed/not-found or proceed to Review using uploaded values.')
          } else {
            shiny::tagList(
              if (nrow(candidates) > 1L) shiny::div(class = "inline-alert warning", shiny::icon("code-branch"), "Multiple candidates found. Proceed to Review & Deduplicate to choose one.") else NULL,
              shiny::div(class = "standards-table-scroll", shiny::tableOutput(ns("selected_candidates_table")))
            )
          },
          if (nrow(provenance)) shiny::tags$details(
            class = "review-advanced-details mt-2",
            shiny::tags$summary("View field-level source provenance"),
            shiny::div(class = "standards-table-scroll", shiny::tableOutput(ns("selected_provenance_table")))
          ) else NULL
        )
      )
    })

    output$selected_candidates_table <- shiny::renderTable({
      row <- selected_enrichment_row()
      enrichment <- current_enrichment()
      shiny::req(row, enrichment)
      candidates <- enrichment$candidates[enrichment$candidates$import_row_id == row$import_row_id[[1L]], , drop = FALSE]
      view <- candidates[, c(
        "selected", "candidate_id", "provider", "preferred_name", "pubchem_cid", "inchikey",
        "molecular_formula", "monoisotopic_mass", "confidence", "classification_status", "class"
      ), drop = FALSE]
      view$selected <- ifelse(view$selected == 1L, "Yes", "No")
      names(view) <- c("Selected", "Candidate", "Provider", "Name", "CID", "InChIKey", "Formula", "Exact mass", "Confidence", "Class status", "Class")
      view
    }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "xs", na = "")

    output$selected_provenance_table <- shiny::renderTable({
      row <- selected_enrichment_row()
      enrichment <- current_enrichment()
      shiny::req(row, enrichment)
      provenance <- enrichment$provenance[enrichment$provenance$import_row_id == row$import_row_id[[1L]], , drop = FALSE]
      view <- provenance[, c("field_name", "input_value", "suggested_value", "source", "source_identifier", "confidence", "retrieved_at"), drop = FALSE]
      names(view) <- c("Field", "Input", "Suggested", "Source", "Source ID", "Confidence", "Retrieved at")
      view
    }, striped = TRUE, hover = TRUE, bordered = FALSE, spacing = "xs", na = "")

    invisible(list(current_batch_id = shiny::reactive(current_batch_id())))
  })
}

standards_empty_ui <- function(ns) {
  shiny::div(
    class = "standards-empty",
    shiny::div(class = "empty-workspace-icon", shiny::icon("flask-vial")),
    shiny::h2("No Project is open"),
    shiny::p("Compounds must be imported into a specific LC–MS method project."),
    shiny::actionButton(ns("go_projects"), "Go to Projects", class = "btn-primary", icon = shiny::icon("folder-open"))
  )
}

standards_workspace_ui <- function(ns, snapshot) {
  locked <- isTRUE(as.logical(snapshot$project$method_locked[[1L]]))
  modes <- paste(c(positive = "ESI+", negative = "ESI-")[snapshot$ion_modes], collapse = " / ")
  shiny::tagList(
    shiny::div(
      class = "page-heading standards-heading",
      shiny::div(shiny::h1("Compounds"), shiny::p("Upload a compound list, persist it to staging, and validate inputs. Enrichment and duplicate checks continue in the same workflow.")),
      shiny::div(class = paste("method-state-pill", if (locked) "locked" else "editable"), shiny::icon(if (locked) "lock" else "lock-open"), if (locked) "Method locked" else "Method editable")
    ),
    shiny::div(
      class = "standards-context-bar",
      shiny::div(shiny::span("Project"), shiny::strong(snapshot$project$name[[1L]])),
      shiny::div(shiny::span("Method"), shiny::strong(paste0("v", snapshot$method$version_number[[1L]], " · ", modes))),
      shiny::div(shiny::span("Library"), shiny::strong(paste0(snapshot$counts$compounds, " compounds"))),
      shiny::div(shiny::span("Current batch"), shiny::uiOutput(ns("current_batch_context")))
    ),
    shiny::div(
      class = "batch-toolbar",
      shiny::div(shiny::strong("Existing batches"), shiny::uiOutput(ns("batch_selector"))),
      shiny::div(class = "batch-toolbar-actions", shiny::uiOutput(ns("cancel_batch_ui")))
    ),
    shiny::tags$details(
      class = "review-advanced-details committed-compounds-drawer mb-3",
      shiny::tags$summary(paste0("Browse & edit committed compounds (", snapshot$counts$compounds, ")")),
      shiny::div(
        DT::dataTableOutput(ns("committed_compounds_dt")),
        shiny::uiOutput(ns("compound_editor"))
      )
    ),
    bslib::navset_card_tab(
      id = ns("standards_steps"),
      bslib::nav_panel(
        title = "1 Import & Validate", value = "import", icon = shiny::icon("file-arrow-up"),
        bslib::layout_columns(
          col_widths = c(4, 8),
          bslib::card(
            bslib::card_header("New import batch"),
            bslib::card_body(
              shiny::textInput(ns("batch_name"), "Batch name", value = paste("Compounds", format(Sys.Date(), "%Y-%m-%d"))),
              shiny::fileInput(ns("standards_file"), "Compound list", accept = c(".xlsx", ".csv", ".tsv"), multiple = FALSE),
              shiny::p(class = "form-text", "Up to 10,000 rows / 20 MB; only name is required (optional exact_mass and reference_rt_min are also supported)."),
              shiny::tags$details(
                class = "review-advanced-details mb-2",
                shiny::tags$summary("Template columns guide (24 columns)"),
                shiny::p(class = "form-text mb-0", paste("Template columns:", paste(standards_template_fields(), collapse = ", ")))
              ),
              shiny::actionButton(ns("preview_upload"), "Parse and preview", class = "btn-outline-secondary btn-sm w-100", icon = shiny::icon("magnifying-glass")),
              shiny::div(
                class = "download-links",
                shiny::downloadLink(ns("download_template"), "Download compound template"),
                shiny::downloadLink(ns("download_demo"), "Download Demo")
              )
            )
          ),
          bslib::card(
            bslib::card_header("Upload preview"),
            bslib::card_body(shiny::uiOutput(ns("upload_preview")))
          )
        ),
        bslib::card(
          bslib::card_header("Input validation"),
          bslib::card_body(shiny::uiOutput(ns("persisted_batch_summary")), shiny::uiOutput(ns("validation_results")))
        )
      ),
      bslib::nav_panel(
        title = "2 Enrich", value = "enrich", icon = shiny::icon("wand-magic-sparkles"),
        bslib::card(
          bslib::card_header("PubChem / CIR / ClassyFire metadata enrichment"),
          bslib::card_body(shiny::uiOutput(ns("enrichment_workspace")))
        )
      ),
      bslib::nav_panel(
        title = "3 Review & Deduplicate", value = "review", icon = shiny::icon("code-compare"),
        mod_standards_review_ui(ns("review_module"))
      ),
      bslib::nav_panel(
        title = "4 Commit", value = "commit", icon = shiny::icon("database"),
        mod_standards_commit_ui(ns("commit_module"))
      )
    )
  )
}

standards_preview_empty_ui <- function() {
  shiny::div(
    class = "preview-empty",
    shiny::icon("file-circle-plus"),
    shiny::h4("Waiting for file preview"),
    shiny::p("After choosing XLSX, CSV, or TSV, check column mapping, row count, SHA-256, and duplicate-file warnings first.")
  )
}

standards_no_batch_ui <- function(message) {
  shiny::div(class = "validation-empty", shiny::icon("inbox"), shiny::p(message))
}

standards_future_step <- function(message) {
  shiny::div(class = "future-step", shiny::icon("road-barrier"), shiny::h3("Later milestones"), shiny::p(message))
}

standard_mini_metric <- function(label, value, icon, tone = "neutral") {
  shiny::div(
    class = paste("standard-mini-metric", tone),
    shiny::div(class = "standard-mini-icon", shiny::icon(icon)),
    shiny::div(shiny::strong(value), shiny::span(label))
  )
}

standards_batch_status_label <- function(x) {
  labels <- c(staged = "Staged", validating = "Validating", enriching = "Enriching", review = "Review", committed = "Committed", failed = "Failed", cancelled = "Cancelled")
  unname(labels[x] %||% x)
}

standards_route_label <- function(x) {
  labels <- c(validate = "Validate correction", enrich = "Enrich auto-complete", review = "Review identity/duplicates")
  unname(labels[x] %||% x)
}

format_file_size <- function(bytes) {
  if (is.na(bytes)) return("Unknown")
  units <- c("B", "KB", "MB", "GB")
  index <- min(floor(log(max(bytes, 1), 1024)) + 1L, length(units))
  paste0(format(round(bytes / 1024^(index - 1L), 2), trim = TRUE), " ", units[[index]])
}

enrichment_heartbeat_age <- function(timestamp, now = Sys.time()) {
  if (is.null(timestamp) || !length(timestamp) || is.na(timestamp[[1L]]) || !nzchar(timestamp[[1L]])) return(Inf)
  parsed <- as.POSIXct(timestamp[[1L]], format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  if (is.na(parsed)) return(Inf)
  max(0, as.numeric(difftime(now, parsed, units = "secs")))
}

compound_amount_summary <- function(rows) {
  vapply(seq_len(nrow(rows)), function(i) {
    parts <- character()
    if (!is.na(rows$purity_value[[i]])) {
      parts <- c(parts, paste0(
        format(rows$purity_value[[i]], trim = TRUE, scientific = FALSE),
        na_blank(rows$purity_unit[[i]])
      ))
    }
    if (!is.na(rows$concentration_value[[i]])) {
      unit <- na_blank(rows$concentration_unit[[i]])
      parts <- c(parts, paste0(
        format(rows$concentration_value[[i]], trim = TRUE, scientific = FALSE),
        if (nzchar(unit)) paste0(" ", unit) else ""
      ))
    }
    paste(parts, collapse = " ")
  }, character(1L))
}

committed_compound_editor_ui <- function(ns, row) {
  shiny::div(
    class = "compound-editor",
    shiny::p(shiny::strong("Compound ID"), shiny::code(row$compound_id[[1L]])),
    shiny::tags$fieldset(
      shiny::tags$legend("Purchase"),
      bslib::layout_columns(
        col_widths = c(6, 6, 3, 3),
        shiny::textInput(ns("edit_supplier"), "Supplier", value = na_blank(row$supplier[[1L]])),
        shiny::textInput(ns("edit_cas_id"), "CAS", value = na_blank(row$cas_id[[1L]])),
        shiny::numericInput(ns("edit_purity_value"), "Purity", value = numeric_input_value(row$purity_value[[1L]]), min = 0, max = 100),
        shiny::textInput(ns("edit_purity_unit"), "Purity unit", value = na_blank(row$purity_unit[[1L]]))
      )
    ),
    shiny::tags$fieldset(
      shiny::tags$legend("Identity"),
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        htmltools::tagAppendAttributes(
          shiny::textInput(
            ns("edit_uploaded_name"), "Uploaded name",
            value = na_blank(coalesce_uploaded_name(row$uploaded_name[[1L]], row$preferred_name[[1L]]))
          ),
          disabled = "disabled"
        ),
        shiny::textInput(ns("edit_preferred_name"), "Confirmed name", value = na_blank(row$preferred_name[[1L]])),
        shiny::textInput(ns("edit_molecular_formula"), "Formula", value = na_blank(row$molecular_formula[[1L]]))
      ),
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        shiny::textInput(ns("edit_pubchem_cid"), "PubChem CID", value = na_blank(row$pubchem_cid[[1L]])),
        shiny::textInput(ns("edit_inchikey"), "InChIKey", value = na_blank(row$inchikey[[1L]])),
        shiny::textInput(ns("edit_canonical_smiles"), "SMILES", value = na_blank(row$canonical_smiles[[1L]]))
      ),
      bslib::layout_columns(
        col_widths = c(3, 3, 3, 3),
        shiny::textInput(ns("edit_hmdb_id"), "HMDB", value = na_blank(row$hmdb_id[[1L]])),
        shiny::textInput(ns("edit_kegg_id"), "KEGG", value = na_blank(row$kegg_id[[1L]])),
        shiny::textInput(ns("edit_chebi_id"), "ChEBI", value = na_blank(row$chebi_id[[1L]])),
        shiny::textInput(ns("edit_lipidmaps_id"), "LIPID MAPS", value = na_blank(row$lipidmaps_id[[1L]]))
      )
    ),
    shiny::tags$fieldset(
      shiny::tags$legend("Storage"),
      bslib::layout_columns(
        col_widths = c(6, 6),
        shiny::textInput(ns("edit_standard_storage_condition"), "Storage condition", value = na_blank(row$standard_storage_condition[[1L]])),
        shiny::textInput(ns("edit_solution_name"), "Solution name", value = na_blank(row$solution_name[[1L]]))
      ),
      bslib::layout_columns(
        col_widths = c(3, 3, 6),
        shiny::numericInput(ns("edit_concentration_value"), "Concentration", value = numeric_input_value(row$concentration_value[[1L]]), min = 0),
        shiny::textInput(ns("edit_concentration_unit"), "Concentration unit", value = na_blank(row$concentration_unit[[1L]])),
        shiny::textInput(ns("edit_solvent"), "Solvent", value = na_blank(row$solvent[[1L]]))
      ),
      bslib::layout_columns(
        col_widths = c(4, 4, 4),
        shiny::textInput(ns("edit_preparation_date"), "Preparation date", value = na_blank(row$preparation_date[[1L]])),
        shiny::textInput(ns("edit_solution_storage_condition"), "Solution storage condition", value = na_blank(row$solution_storage_condition[[1L]])),
        shiny::textAreaInput(ns("edit_notes"), "Notes", value = na_blank(row$notes[[1L]]), rows = 2)
      )
    ),
    shiny::actionButton(ns("save_compound"), "Save compound", class = "btn-primary", icon = shiny::icon("floppy-disk"))
  )
}
