mod_raw_files_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "raw-files-page", shiny::uiOutput(ns("page")))
}

mod_raw_files_server <- function(id, current_project, refresh_project = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    local_refresh <- shiny::reactiveVal(0L)
    upload_result <- shiny::reactiveVal(NULL)
    last_project_root <- shiny::reactiveVal(NULL)
    mapping_upload_preview <- shiny::reactiveVal(NULL)
    last_processing_token <- shiny::reactiveVal(NULL)
    last_upload_token <- shiny::reactiveVal(NULL)
    upload_context <- shiny::reactiveVal(NULL)

    upload_task <- shiny::ExtendedTask$new(function(project_root, files, fallback_mode, batch_name, token) {
      promises::future_promise({
        result <- import_raw_file_batch(
          project_root, files,
          fallback_ion_mode = fallback_mode,
          batch_name = batch_name,
          actor = "user"
        )
        list(token = token, project_root = project_root, result = result)
      }, seed = TRUE)
    })

    processing_task <- shiny::ExtendedTask$new(function(project_root, run_ids, token) {
      promises::future_promise({
        list(token = token, results = run_raw_processing_batch(project_root, run_ids, actor = "user"))
      }, seed = TRUE)
    })

    project <- shiny::reactive({
      local_refresh()
      value <- current_project()
      if (is.null(value)) NULL else project_snapshot(value$root)
    })

    workspace <- shiny::reactive({
      snapshot <- project()
      shiny::req(snapshot)
      raw_file_workspace(snapshot$root, import_batch_id = trim_to_null(input$overview_import_batch_id))
    })

    processing_workspace <- shiny::reactive({
      snapshot <- project()
      shiny::req(snapshot)
      raw_processing_workspace(snapshot$root)
    })

    shiny::observeEvent(current_project(), {
      value <- current_project()
      root <- if (is.null(value)) NULL else value$root
      if (identical(root, last_project_root())) return()
      last_project_root(root)
      upload_result(NULL)
      mapping_upload_preview(NULL)
      local_refresh(local_refresh() + 1L)
    }, ignoreInit = FALSE)

    shiny::observeEvent(input$go_projects, {
      bslib::nav_select("main_navigation", "Projects", session = session$rootScope())
    })

    output$page <- shiny::renderUI({
      value <- current_project()
      if (is.null(value)) return(raw_files_empty_ui(ns))
      snapshot <- project_snapshot(value$root)
      raw_files_workspace_ui(
        ns, snapshot,
        overview_batch_id = isolate(input$overview_import_batch_id %||% ""),
        mapping_batch_id = isolate(input$mapping_compound_batch_id %||% ""),
        mapping_name_source = isolate(input$mapping_name_source %||% "uploaded_name")
      )
    })

    output$summary_cards <- shiny::renderUI({
      summary <- workspace()$summary
      shiny::div(
        class = "raw-summary-grid",
        raw_summary_card("Raw files", summary$raw_files, "file-waveform"),
        raw_summary_card("positive", summary$positive_files, "circle-plus"),
        raw_summary_card("negative", summary$negative_files, "circle-minus"),
        raw_summary_card("MS1 scans", summary$ms1_scans, "chart-column"),
        raw_summary_card("MS2 scans", summary$ms2_scans, "chart-simple"),
        raw_summary_card("Validation notes", summary$warnings + summary$invalid, "triangle-exclamation",
                         if (summary$warnings + summary$invalid) "warning" else "success")
      )
    })

    file_table_data <- shiny::reactive({
      files <- workspace()$files
      if (!nrow(files)) return(data.frame(Status = "No raw files uploaded yet."))
      processing <- processing_workspace()$files
      processing <- processing[match(files$raw_file_id, processing$raw_file_id), , drop = FALSE]
      collision_energy <- vapply(files$collision_energies_json, function(value) {
        if (is.na(value) || !nzchar(value)) return("—")
        parsed <- tryCatch(jsonlite::fromJSON(value), error = function(e) character())
        if (!length(parsed)) "—" else paste(parsed, collapse = ", ")
      }, character(1L), USE.NAMES = FALSE)
      rt_range <- ifelse(
        is.na(files$start_rt_min) | is.na(files$end_rt_min), "—",
        paste0(format(round(files$start_rt_min, 2), trim = TRUE), "–",
               format(round(files$end_rt_min, 2), trim = TRUE))
      )
      data.frame(
        `Raw File ID` = files$raw_file_id,
        Sample = ifelse(is.na(files$sample_name), files$acquisition_label, files$sample_name),
        Mode = ifelse(files$ion_mode == "positive", "ESI+", "ESI-"),
        MS1 = files$ms1_scan_count,
        MS2 = files$ms2_scan_count,
        `CE` = collision_energy,
        `RT range (min)` = rt_range,
        Mapping = paste0(ifelse(is.na(processing$mapped_compounds), 0L, processing$mapped_compounds), " compounds"),
        Peaks = ifelse(is.na(processing$detected_peak_count), "—", processing$detected_peak_count),
        Candidates = ifelse(is.na(processing$candidate_match_count), "—", processing$candidate_match_count),
        `With MS2` = ifelse(is.na(processing$candidate_with_ms2_count), "—", processing$candidate_with_ms2_count),
        Processing = ifelse(is.na(processing$run_status), raw_file_status_label(files$processing_status),
                            raw_processing_run_label(processing$run_status)),
        check.names = FALSE
      )
    })

    output$file_table <- DT::renderDT({
      view <- file_table_data()
      if (identical(names(view), "Status")) {
        return(DT::datatable(view, rownames = FALSE, options = list(dom = "t")))
      }
      DT::datatable(
        view, rownames = FALSE,
        selection = list(mode = "single", selected = 1L, target = "row"),
        filter = "top",
        class = "compact stripe hover",
        options = list(pageLength = 10, scrollX = TRUE, autoWidth = FALSE, order = list(list(0, "desc")))
      )
    }, server = FALSE)

    selected_file <- shiny::reactive({
      files <- workspace()$files
      selected <- input$file_table_rows_selected
      if (!nrow(files) || !length(selected) || selected[[1L]] > nrow(files)) return(NULL)
      files[selected[[1L]], , drop = FALSE]
    })

    selected_processing_file <- shiny::reactive({
      file <- selected_file()
      if (is.null(file)) return(NULL)
      processing <- processing_workspace()$files
      processing[processing$raw_file_id == file$raw_file_id[[1L]], , drop = FALSE]
    })

    output$file_detail <- shiny::renderUI({
      file <- selected_file()
      if (is.null(file)) {
        return(shiny::div(class = "raw-detail-empty", shiny::icon("arrow-pointer"), "Select a file in the table above to see validation details."))
      }
      completeness <- function(value) {
        if (is.na(value)) "—" else paste0(round(100 * value, 1), "%")
      }
      collision_energy <- if (is.na(file$collision_energies_json[[1L]])) "—" else {
        values <- tryCatch(jsonlite::fromJSON(file$collision_energies_json[[1L]]), error = function(e) character())
        if (length(values)) paste(values, collapse = ", ") else "—"
      }
      processing <- selected_processing_file()
      processing_note <- if (is.null(processing) || !nrow(processing) || is.na(processing$run_status[[1L]])) {
        "XCMS has not run. Peak detection starts automatically when new files are uploaded."
      } else if (processing$run_status[[1L]] == "completed") {
        paste0(
          "XCMS finished: ", processing$detected_peak_count[[1L]], " peaks, ",
          processing$qualified_peak_count[[1L]], " passed basic QC, ",
          processing$candidate_match_count[[1L]], " candidate matches, of which ",
          processing$candidate_with_ms2_count[[1L]], " linked MS2."
        )
      } else if (processing$run_status[[1L]] == "failed") {
        paste0("XCMS run failed: ", na_display(processing$error_message[[1L]], "Unknown error"))
      } else {
        paste0("XCMS status: ", raw_processing_run_label(processing$run_status[[1L]]), "; ", na_display(processing$progress_message[[1L]]))
      }
      shiny::div(
        class = "raw-detail-grid",
        shiny::div(
          shiny::h4(paste0(file$raw_file_id[[1L]], " · ", file$original_file_name[[1L]])),
          raw_detail_row("Path in project", file$stored_relative_path[[1L]]),
          raw_detail_row("SHA-256", file$checksum_sha256[[1L]], code = TRUE),
          raw_detail_row("File size", raw_format_file_size(file$file_size_bytes[[1L]])),
          raw_detail_row("Sample name", file$sample_name[[1L]]),
          raw_detail_row("Acquisition label", file$acquisition_label[[1L]]),
          raw_detail_row("Sample group", file$sample_group[[1L]])
        ),
        shiny::div(
          shiny::h4("Acquisition and spectrum info"),
          raw_detail_row("Instrument", paste(na_display(file$instrument_manufacturer[[1L]]), na_display(file$instrument_model[[1L]]))),
          raw_detail_row("Acquisition software", file$acquisition_software[[1L]]),
          raw_detail_row("Collision energy", collision_energy),
          raw_detail_row("Isolation window", display_number(file$isolation_window_mz[[1L]], " m/z")),
          raw_detail_row("Precursor m/z completeness", completeness(file$precursor_mz_completeness[[1L]])),
          raw_detail_row("Precursor charge completeness", completeness(file$precursor_charge_completeness[[1L]]))
        ),
        shiny::div(class = paste("raw-validation-note", file$validation_status[[1L]]),
                   shiny::strong(paste0("Format checks:", raw_file_status_label(file$validation_status[[1L]]))),
                   shiny::p(na_display(file$validation_message[[1L]], "No format or metadata issues found.")),
                   shiny::tags$small(processing_note))
      )
    })

    mapping_compound_data <- shiny::reactive({
      if (length(input$file_table_rows_selected %||% integer()) != 1L) return(data.frame())
      file <- selected_file()
      if (is.null(file)) return(data.frame())
      raw_mapping_compounds(
        project()$root, file$raw_file_id[[1L]],
        compound_batch_id = trim_to_null(input$mapping_compound_batch_id)
      )
    })

    output$mapping_compound_table <- DT::renderDT({
      compounds <- mapping_compound_data()
      if (!nrow(compounds)) {
        selected_count <- length(input$file_table_rows_selected %||% integer())
        message <- if (selected_count > 1L) {
          "Multiple Raw Files are selected. For manual mapping, select only one file."
        } else if (is.null(selected_file())) {
          "Select one raw file in Raw File Overview first."
        } else {
          "This file's ion mode has no mappable committed Compound."
        }
        return(DT::datatable(data.frame(Status = message), rownames = FALSE, options = list(dom = "t")))
      }
      checked <- compounds$compound_id[compounds$mapped == 1L]
      view <- data.frame(
        Select = sprintf(
          '<input type="checkbox" class="raw-mapping-checkbox" value="%s"%s aria-label="Select %s">',
          compounds$compound_id, ifelse(compounds$mapped == 1L, " checked", ""),
          htmltools::htmlEscape(coalesce_uploaded_name(compounds$uploaded_name, compounds$preferred_name), attribute = TRUE)
        ),
        `Compound ID` = compounds$compound_id,
        `Uploaded name` = coalesce_uploaded_name(compounds$uploaded_name, compounds$preferred_name),
        `Confirmed name` = compounds$preferred_name,
        CAS = ifelse(is.na(compounds$cas_id), "—", compounds$cas_id),
        `Targets generated` = compounds$ion_target_count,
        `Current Mapping` = ifelse(compounds$mapped == 1L, "Added", "Not added"),
        check.names = FALSE
      )
      callback <- DT::JS(sprintf(
        "var selected = new Set(%s);\n\
         function publishMappingSelection() {\n\
           Shiny.setInputValue('%s', Array.from(selected), {priority: 'event'});\n\
         }\n\
         function redrawChecks() {\n\
           table.rows({page: 'current'}).nodes().to$().find('input.raw-mapping-checkbox').each(function() {\n\
             $(this).prop('checked', selected.has($(this).val()));\n\
           });\n\
         }\n\
         table.on('change', 'input.raw-mapping-checkbox', function() {\n\
           var id = $(this).val();\n\
           if ($(this).prop('checked')) selected.add(id); else selected.delete(id);\n\
           publishMappingSelection();\n\
         });\n\
         table.on('draw', redrawChecks);\n\
         $('#%s').off('click.rawMapping').on('click.rawMapping', function() {\n\
           table.rows({search: 'applied'}).nodes().to$().find('input.raw-mapping-checkbox').each(function() { selected.add($(this).val()); });\n\
           redrawChecks(); publishMappingSelection();\n\
         });\n\
         $('#%s').off('click.rawMapping').on('click.rawMapping', function() {\n\
           selected.clear(); redrawChecks(); publishMappingSelection();\n\
         });\n\
         redrawChecks(); publishMappingSelection();",
        as.character(jsonlite::toJSON(unname(checked), auto_unbox = FALSE)),
        ns("mapping_checked_ids"), ns("select_filtered_mappings"), ns("clear_mapping_selection")
      ))
      DT::datatable(
        view, rownames = FALSE, escape = FALSE, filter = "top", callback = callback,
        class = "compact stripe hover raw-mapping-table",
        options = list(
          pageLength = 15, lengthMenu = c(15, 30, 50, 100), scrollX = TRUE,
          order = list(list(2, "asc")),
          columnDefs = list(
            list(orderable = FALSE, searchable = FALSE, width = "42px", targets = 0),
            list(width = "110px", targets = 1)
          )
        )
      )
    }, server = FALSE)

    output$mapping_current_file <- shiny::renderUI({
      file <- selected_file()
      selected_rows <- input$file_table_rows_selected %||% integer()
      if (length(selected_rows) > 1L) {
        return(shiny::div(class = "inline-alert warning", "Multiple Raw Files are selected. Keep only one file for manual mapping."))
      }
      if (is.null(file)) return(shiny::span(class = "text-muted", "No raw file selected"))
      mapped <- mapping_compound_data()
      shiny::tagList(
        shiny::strong(paste0(file$raw_file_id[[1L]], " · ", file$sample_name[[1L]], " · ", if (file$ion_mode[[1L]] == "positive") "ESI+" else "ESI-")),
        shiny::span(class = "text-muted", paste0("Currently mapped: ", sum(mapped$mapped == 1L), " metabolites"))
      )
    })

    output$mapping_selection_note <- shiny::renderUI({
      files <- workspace()$files
      selected <- input$file_table_rows_selected %||% integer()
      if (!length(selected)) return(shiny::span(class = "text-muted", "No file selected"))
      selected <- selected[selected <= nrow(files)]
      if (!length(selected)) return(shiny::span(class = "text-muted", "No file selected"))
      if (length(selected) > 1L) return(shiny::span(paste0("Selected ", length(selected), " files · select only one for mapping")))
      current <- files[selected[[1L]], , drop = FALSE]
      shiny::span(paste0("Current mapping:", current$raw_file_id[[1L]], " · ", current$sample_name[[1L]]))
    })

    shiny::observeEvent(input$save_mapping, {
      file <- selected_file()
      if (length(input$file_table_rows_selected %||% integer()) > 1L) {
        shiny::showNotification("Manual mapping applies to one Raw File at a time; deselect extras.", type = "warning")
        return()
      }
      if (is.null(file)) {
        shiny::showNotification("Select a Raw File first.", type = "warning")
        return()
      }
      compounds <- merge_raw_mapping_selection(
        raw_mapping_compounds(project()$root, file$raw_file_id[[1L]]),
        mapping_compound_data(),
        input$mapping_checked_ids
      )
      result <- tryCatch({
        save_raw_file_mapping(project()$root, file$raw_file_id[[1L]], compounds, mapping_source = "manual", actor = "user")
        rematch_current_raw_file(project()$root, file$raw_file_id[[1L]], actor = "user")
        TRUE
      }, error = function(e) {
        shiny::showNotification(conditionMessage(e), type = "error", duration = 9)
        FALSE
      })
      if (!result) return()
      local_refresh(local_refresh() + 1L)
      if (is.function(refresh_project)) refresh_project()
      shiny::showNotification(
        paste0("Added ", length(compounds), " metabolites to ", file$raw_file_id[[1L]], "; existing peak-detection results were rematched."),
        type = "message", duration = 8
      )
    })

    parse_mapping_upload <- function() {
      upload <- input$mapping_file
      if (is.null(upload) || !nrow(upload)) return(FALSE)
      parsed <- tryCatch(
        read_raw_mapping_upload(
          project()$root, upload$datapath[[1L]], upload$name[[1L]],
          name_source = input$mapping_name_source %||% "uploaded_name"
        ),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 9)
          NULL
        }
      )
      mapping_upload_preview(parsed)
      !is.null(parsed)
    }

    shiny::observeEvent(list(input$mapping_file, input$mapping_name_source), {
      if (is.null(input$mapping_file) || !nrow(input$mapping_file)) return()
      parse_mapping_upload()
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$preview_mapping_upload, {
      upload <- input$mapping_file
      if (is.null(upload) || !nrow(upload)) {
        shiny::showNotification("Select a mapping table first.", type = "warning")
        return()
      }
      parse_mapping_upload()
    })

    output$mapping_upload_preview <- DT::renderDT({
      preview <- mapping_upload_preview()
      if (is.null(preview)) return(DT::datatable(data.frame(Status = "The mapping table has not been previewed."), rownames = FALSE, options = list(dom = "t")))
      DT::datatable(preview, rownames = FALSE, class = "compact stripe", options = list(pageLength = 8, scrollX = TRUE))
    }, server = FALSE)

    shiny::observeEvent(input$apply_mapping_upload, {
      preview <- mapping_upload_preview()
      if (is.null(preview)) {
        shiny::showNotification("Preview the mapping table first.", type = "warning")
        return()
      }
      result <- tryCatch(apply_raw_mapping_upload(project()$root, preview, actor = "user"), error = function(e) e)
      if (inherits(result, "error")) {
        shiny::showNotification(conditionMessage(result), type = "error", duration = 9)
        return()
      }
      for (raw_file_id in unique(preview$raw_file_id[preview$status == "matched"])) {
        rematch_current_raw_file(project()$root, raw_file_id, actor = "user")
      }
      local_refresh(local_refresh() + 1L)
      if (is.function(refresh_project)) refresh_project()
      shiny::showNotification(paste0("Applied ", result, " Raw File–Compound mappings."), type = "message")
    })

    output$download_mapping_template <- shiny::downloadHandler(
      filename = function() "raw_file_compound_mapping_template.csv",
      content = function(path) utils::write.csv(raw_mapping_template(), path, row.names = FALSE, na = "")
    )

    output$processing_status <- shiny::renderUI({
      shiny::invalidateLater(1200, session)
      status <- processing_task$status()
      persisted <- processing_workspace()$files
      running <- sum(persisted$run_status %in% c("queued", "running"), na.rm = TRUE)
      failed <- sum(persisted$run_status == "failed", na.rm = TRUE)
      completed <- sum(persisted$run_status == "completed", na.rm = TRUE)
      shiny::div(
        class = paste("raw-task-state", if (identical(status, "running") || running) "running" else if (failed) "warning" else "idle"),
        shiny::icon(if (identical(status, "running") || running) "spinner" else if (failed) "triangle-exclamation" else "circle-check"),
        shiny::div(
          shiny::strong(if (identical(status, "running") || running) "A background task is running" else "Peak detection, matching, and EIC prep"),
          shiny::p(paste0("Completed ", completed, " · running/queued ", running, " · failed ", failed,
                          ". Only mapped files that have not already succeeded are processed."))
        )
      )
    })

    shiny::observe({
      status <- processing_task$status()
      if (identical(status, "success")) {
        completed <- processing_task$result()
        if (!identical(last_processing_token(), completed$token)) {
          last_processing_token(completed$token)
          local_refresh(local_refresh() + 1L)
          if (is.function(refresh_project)) refresh_project()
          failures <- sum(vapply(completed$results, function(x) !is.null(x$error), logical(1L)))
          shiny::showNotification(
            paste0("XCMS batch finished: succeeded ", length(completed$results) - failures, ", failed ", failures, "."),
            type = if (failures) "warning" else "message", duration = 10
          )
        }
      } else if (identical(status, "error")) {
        tryCatch(processing_task$result(), error = function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = 10))
      }
    })

    output$candidate_summary <- DT::renderDT({
      candidates <- processing_workspace()$candidates
      if (!nrow(candidates)) return(DT::datatable(data.frame(Status = "No candidate peaks generated yet."), rownames = FALSE, options = list(dom = "t")))
      selected <- input$file_table_rows_selected %||% integer()
      files <- workspace()$files
      selected <- selected[selected <= nrow(files)]
      if (length(selected)) candidates <- candidates[candidates$raw_file_id %in% files$raw_file_id[selected], , drop = FALSE]
      if (!nrow(candidates)) return(DT::datatable(data.frame(Status = "The selected file has no candidate peaks."), rownames = FALSE, options = list(dom = "t")))
      names(candidates) <- c("Raw File", "Compound ID", "Compound", "Adducts", "Ion peaks", "MS2 spectra")
      DT::datatable(candidates, rownames = FALSE, filter = "top", class = "compact stripe hover",
                    options = list(pageLength = 10, scrollX = TRUE))
    }, server = FALSE)

    shiny::observeEvent(input$start_full_processing, {
      if (identical(processing_task$status(), "running")) {
        shiny::showNotification("A peak-detection task is already running.", type = "warning")
        return()
      }
      snapshot <- project()
      pending <- raw_files_pending_processing(snapshot$root)
      if (!length(pending)) {
        shiny::showNotification(raw_files_no_pending_processing_message(), type = "warning")
        return()
      }
      parameters <- list(
        ppm = input$xcms_ppm %||% 10, peakwidth_min_sec = input$peakwidth_min %||% 3,
        peakwidth_max_sec = input$peakwidth_max %||% 30, snthresh = input$sn_threshold %||% 5,
        min_apex_intensity = input$min_apex_intensity %||% 1000,
        match_ppm = input$match_ppm %||% 10, rt_window_min = input$rt_window_min %||% 0.3
      )
      run_ids <- tryCatch(
        start_mapped_raw_processing(snapshot$root, parameters, actor = "user"),
        error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
          character()
        }
      )
      if (!length(run_ids)) return()
      processing_task$invoke(snapshot$root, run_ids, paste(utc_now(), runif(1L), sep = "-"))
      local_refresh(local_refresh() + 1L)
      shiny::showNotification(
        paste0("Started ", length(run_ids), " files for peak detection, matching, and EIC prep."),
        type = "message", duration = 8
      )
    })

    shiny::observeEvent(input$open_eic_review, {
      bslib::nav_select("main_navigation", "MS1 EIC Review", session = session$rootScope())
    })

    output$upload_result_ui <- shiny::renderUI({
      result <- upload_result()
      if (is.null(result)) return(NULL)
      counts <- table(factor(result$results$status, levels = c("imported", "duplicate", "failed")))
      bslib::card(
        class = "raw-upload-result-card",
        bslib::card_header(shiny::strong(paste0("Batch ", result$batch_id, " · upload results"))),
        bslib::card_body(
          shiny::p(class = "text-muted", paste0(
            "Succeeded ", counts[["imported"]], " · duplicates ", counts[["duplicate"]], " · failed ", counts[["failed"]]
          )),
          DT::dataTableOutput(ns("upload_result_table"))
        )
      )
    })

    output$upload_status <- shiny::renderUI({
      status <- upload_task$status()
      context <- upload_context()
      if (!identical(status, "running") || is.null(context)) return(NULL)
      shiny::div(
        class = "raw-task-state running raw-upload-state",
        shiny::icon("spinner"),
        shiny::div(
          shiny::strong("Uploading, validating, and reading raw data"),
          shiny::p(paste0(
            "Processing ", context$file_count, " files. The page stays responsive; scan statistics appear when finished and XCMS peak detection starts."
          ))
        )
      )
    })

    output$upload_action <- shiny::renderUI({
      running <- identical(upload_task$status(), "running")
      shiny::actionButton(
        ns("upload"), if (running) "Working…" else "Upload and validate",
        icon = shiny::icon(if (running) "spinner" else "cloud-arrow-up"),
        class = "btn-primary", disabled = if (running) "disabled" else NULL
      )
    })

    output$upload_result_table <- DT::renderDT({
      result <- upload_result()
      shiny::req(result)
      view <- result$results
      names(view) <- c("File", "Status", "Raw File ID", "Mode", "Message")
      view$Mode <- ifelse(is.na(view$Mode), "—", ifelse(view$Mode == "positive", "ESI+", "ESI-"))
      DT::datatable(view, rownames = FALSE, class = "compact stripe", options = list(dom = "t", scrollX = TRUE))
    }, server = FALSE)

    shiny::observeEvent(input$upload, {
      if (identical(upload_task$status(), "running")) {
        shiny::showNotification("A raw-data upload task is already running.", type = "warning")
        return()
      }
      selected <- input$raw_files
      if (is.null(selected) || !nrow(selected)) {
        shiny::showNotification("Select at least one mzML or mzXML file first.", type = "warning")
        return()
      }
      snapshot <- project()
      files <- data.frame(
        source_path = selected$datapath,
        original_name = selected$name,
        stringsAsFactors = FALSE
      )
      token <- paste(utc_now(), runif(1L), sep = "-")
      upload_context(list(token = token, project_root = snapshot$root, file_count = nrow(files)))
      upload_task$invoke(
        snapshot$root, files, input$fallback_mode %||% "auto",
        input$batch_name, token
      )
    })

    shiny::observe({
      status <- upload_task$status()
      if (identical(status, "error")) {
        tryCatch(upload_task$result(), error = function(e) {
          shiny::showNotification(conditionMessage(e), type = "error", duration = 10)
        })
        upload_context(NULL)
        return()
      }
      if (!identical(status, "success")) return()
      completed <- upload_task$result()
      if (identical(last_upload_token(), completed$token)) return()
      last_upload_token(completed$token)
      result <- completed$result
      upload_result(result)
      local_refresh(local_refresh() + 1L)
      if (is.function(refresh_project)) refresh_project()
      session$onFlushed(function() {
        bslib::nav_select("main_navigation", "Raw Files", session = session$rootScope())
      }, once = TRUE)
      imported <- sum(result$results$status == "imported")
      upload_context(NULL)
      shiny::showNotification(
        paste0("Imported ", imported, " raw files and finished metadata checks. After Sample Mapping, start peak detection, matching, and EIC prep together in step 4."),
        type = "message", duration = 10
      )
    })

    invisible(list(workspace = workspace, upload_result = shiny::reactive(upload_result())))
  })
}

raw_files_empty_ui <- function(ns = NULL) {
  module_empty_project_ui(
    "file-waveform",
    "Open a Project first",
    "Raw Files copies mzML/mzXML into the current project and reads sample and scan information.",
    ns = ns
  )
}

raw_files_workspace_ui <- function(ns, snapshot, overview_batch_id = "", mapping_batch_id = "",
                                   mapping_name_source = "uploaded_name") {
  raw_batches <- list_raw_file_import_batches(snapshot$root)
  overview_choices <- c("All batches" = "")
  if (nrow(raw_batches)) {
    overview_labels <- paste0(raw_batches$name, " · ", raw_batches$batch_id)
    overview_choices <- c(overview_choices, stats::setNames(raw_batches$batch_id, overview_labels))
  }
  if (!nzchar(overview_batch_id %||% "") || !(overview_batch_id %in% overview_choices)) overview_batch_id <- ""

  compound_batches <- list_compound_import_batches(snapshot$root)
  mapping_choices <- c("All import batches" = "")
  if (nrow(compound_batches)) {
    mapping_labels <- paste0(compound_batches$name, " · ", compound_batches$compound_count, " compounds")
    mapping_choices <- c(mapping_choices, stats::setNames(compound_batches$batch_id, mapping_labels))
  }
  if (!nzchar(mapping_batch_id %||% "") || !(mapping_batch_id %in% mapping_choices)) mapping_batch_id <- ""

  shiny::tagList(
    shiny::div(
      class = "page-heading raw-files-heading",
      shiny::div(
        shiny::h1("Raw Files"),
        shiny::p("Upload mzML/mzXML and auto-detect sample, ion mode, and MS1/MS2 scan summaries. After metabolite mapping, run peak detection, matching, and EIC Review prep in one step.")
      ),
      shiny::div(class = "project-status active", shiny::icon("folder-open"), shiny::span(snapshot$project$name[[1L]]))
    ),
    bslib::card(
      class = "raw-upload-card",
      bslib::card_header(shiny::strong("1. Upload & Validate")),
      bslib::card_body(
        shiny::div(
          class = "raw-upload-grid",
          shiny::fileInput(ns("raw_files"), "Raw data", multiple = TRUE,
                           accept = c(".mzML", ".mzXML"), buttonLabel = "Choose files", placeholder = "You can select multiple mzML / mzXML files"),
          shiny::textInput(ns("batch_name"), "Batch name", placeholder = paste0("Raw files ", Sys.Date())),
          shiny::selectInput(ns("fallback_mode"), "Ion mode when metadata is missing",
                             choices = c("Auto-detect" = "auto", "ESI positive" = "positive", "ESI negative" = "negative")),
          shiny::div(class = "raw-upload-action", shiny::uiOutput(ns("upload_action")))
        ),
        shiny::p(class = "raw-upload-note",
                 "After upload, files are copied in the background into the project's raw/positive or raw/negative folder and scanned for scan counts, RT range, instrument, and precursor completeness. Peak detection, ion matching, and EIC prep start together in step 4 after Sample Mapping."),
        shiny::uiOutput(ns("upload_status"))
      )
    ),
    shiny::uiOutput(ns("upload_result_ui")),
    shiny::uiOutput(ns("summary_cards")),
    bslib::card(
      class = "raw-file-table-card",
      bslib::card_header(
        shiny::div(shiny::strong("2. Raw File Overview"),
                   shiny::span(class = "text-muted", "Click a file row to inspect details or map compounds manually."))
      ),
      bslib::card_body(
        shiny::selectInput(
          ns("overview_import_batch_id"), "Filter by raw-file import batch",
          choices = overview_choices, selected = overview_batch_id
        ),
        DT::dataTableOutput(ns("file_table")),
        shiny::tags$details(
          class = "review-advanced-details mt-3",
          shiny::tags$summary("Selected file metadata & validation details"),
          shiny::uiOutput(ns("file_detail"))
        )
      )
    ),
    bslib::card(
      class = "raw-mapping-card",
      bslib::card_header(
        shiny::div(shiny::strong("3. Sample Mapping"), shiny::uiOutput(ns("mapping_selection_note")))
      ),
      bslib::card_body(
        bslib::navset_pill(
          bslib::nav_panel(
            "Manual mapping",
            shiny::div(class = "raw-mapping-current-file mt-3", shiny::uiOutput(ns("mapping_current_file"))),
            shiny::p(class = "text-muted", 'Select one file in Raw File Overview above, check metabolites in the table, then click "Add to this raw file".'),
            shiny::selectInput(
              ns("mapping_compound_batch_id"), "Filter by compound import batch",
              choices = mapping_choices, selected = mapping_batch_id
            ),
            shiny::div(
              class = "raw-mapping-checkbox-actions",
              shiny::actionButton(ns("select_filtered_mappings"), "Select all current filter results", icon = shiny::icon("check-double"), class = "btn-outline-secondary"),
              shiny::actionButton(ns("clear_mapping_selection"), "Clear checks", icon = shiny::icon("eraser"), class = "btn-outline-secondary"),
              shiny::span(class = "text-muted", "The table can be searched by name, Compound ID, and CAS")
            ),
            DT::dataTableOutput(ns("mapping_compound_table")),
            shiny::actionButton(ns("save_mapping"), "Add to this raw file", icon = shiny::icon("plus"), class = "btn-primary")
          ),
          bslib::nav_panel(
            "Upload mapping table",
            shiny::div(
              class = "raw-mapping-upload mt-3",
              shiny::fileInput(ns("mapping_file"), "Mapping table", accept = c(".xlsx", ".csv", ".tsv")),
              shiny::radioButtons(
                ns("mapping_name_source"),
                "Match compound_name against",
                choices = c("Uploaded name" = "uploaded_name", "Confirmed name" = "preferred_name"),
                selected = mapping_name_source %||% "uploaded_name",
                inline = TRUE
              ),
              shiny::p(class = "text-muted", "By default, match against uploaded name. If the mapping table uses confirmed names from Review, choose confirmed name."),
              shiny::div(
                class = "raw-mapping-actions",
                shiny::downloadButton(ns("download_mapping_template"), "Download blank template", class = "btn-outline-secondary"),
                shiny::actionButton(ns("preview_mapping_upload"), "Preview matches", icon = shiny::icon("magnifying-glass"), class = "btn-outline-primary"),
                shiny::actionButton(ns("apply_mapping_upload"), "Apply matched rows", icon = shiny::icon("check"), class = "btn-primary")
              )
            ),
            DT::dataTableOutput(ns("mapping_upload_preview"))
          )
        )
      )
    ),
    bslib::card(
      class = "raw-processing-card",
      bslib::card_header(shiny::strong("4. Peak detection, matching, and EIC prep")),
      bslib::card_body(
        shiny::uiOutput(ns("processing_status")),
        shiny::tags$details(
          class = "raw-processing-parameters review-advanced-details mb-2",
          shiny::tags$summary("Peak detection and matching parameters (default: centWave 10 ppm, 3–30 s, S/N ≥ 5 · match 10 ppm)"),
          bslib::layout_columns(
            col_widths = c(3, 3, 3, 3),
            shiny::numericInput(ns("xcms_ppm"), "centWave ppm", 10, min = 1),
            shiny::numericInput(ns("peakwidth_min"), "Min peak width (sec)", 3, min = 1),
            shiny::numericInput(ns("peakwidth_max"), "Max peak width (sec)", 30, min = 2),
            shiny::numericInput(ns("sn_threshold"), "centWave S/N", 5, min = 0)
          ),
          bslib::layout_columns(
            col_widths = c(4, 4, 4),
            shiny::numericInput(ns("min_apex_intensity"), "Min peak height", 1000, min = 0),
            shiny::numericInput(ns("match_ppm"), "Mass error (ppm)", 10, min = 1),
            shiny::numericInput(ns("rt_window_min"), "Reference RT window (min)", 0.3, min = 0.01, step = 0.05)
          )
        ),
        shiny::p(
          class = "text-muted",
          "Finish Sample Mapping first. Checking files in Overview does not start peak detection. Preview matches are not saved until you apply matched rows."
        ),
        shiny::div(
          class = "raw-processing-toolbar",
          shiny::actionButton(
            ns("start_full_processing"), "Detect peaks, match, and prepare EIC Review",
            icon = shiny::icon("play"), class = "btn-primary"
          ),
          shiny::actionButton(ns("open_eic_review"), "Continue to MS1 EIC Review", icon = shiny::icon("arrow-right"), class = "btn-success")
        ),
        shiny::hr(),
        shiny::h4("Candidate Match Summary"),
        shiny::p(class = "text-muted", "One compound per raw file per row. Adducts = Ion Target count in that ion mode; ion peaks = matched chromatographic peaks; MS2 spectra = MS2 spectra linked to those peaks."),
        DT::dataTableOutput(ns("candidate_summary"))
      )
    )
  )
}

raw_processing_run_label <- function(status) {
  labels <- c(queued = "Waiting for peak detection", running = "Detecting peaks", completed = "Peak detection finished", failed = "Peak detection failed")
  unname(labels[status] %||% status)
}

raw_summary_card <- function(label, value, icon, state = NULL) {
  shiny::div(
    class = paste("raw-summary-card", state %||% ""),
    shiny::div(class = "raw-summary-icon", shiny::icon(icon)),
    shiny::div(shiny::strong(format(value, big.mark = ",")), shiny::span(label))
  )
}

raw_detail_row <- function(label, value, code = FALSE) {
  value <- na_display(value)
  shiny::div(class = "raw-detail-row", shiny::span(label),
             if (code) shiny::code(value) else shiny::strong(value))
}

na_display <- function(value, fallback = "—") {
  if (is.null(value) || !length(value) || is.na(value[[1L]]) || !nzchar(trimws(as.character(value[[1L]])))) fallback else as.character(value[[1L]])
}

raw_format_file_size <- function(bytes) {
  if (is.null(bytes) || !length(bytes) || is.na(bytes)) return("—")
  units <- c("B", "KB", "MB", "GB", "TB")
  index <- min(floor(log(max(bytes, 1), 1024)) + 1L, length(units))
  paste0(format(round(bytes / 1024^(index - 1L), if (index == 1L) 0 else 1), trim = TRUE), " ", units[[index]])
}
