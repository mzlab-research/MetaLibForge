mod_library_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "library-page", shiny::uiOutput(ns("page")))
}

mod_library_server <- function(id, current_project, refresh_project = NULL) {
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

    shiny::observeEvent(input$go_projects, {
      bslib::nav_select("main_navigation", "Projects", session = session$rootScope())
    })

    coverage <- shiny::reactive({
      snapshot <- project()
      shiny::req(snapshot)
      library_compound_coverage(snapshot$root)
    })

    filtered_coverage <- shiny::reactive({
      rows <- coverage()
      if (!nrow(rows)) return(rows)
      mode <- input$library_status_filter %||% "all"
      if (identical(mode, "with_ms2")) return(rows[rows$library_entry_count > 0L, , drop = FALSE])
      if (identical(mode, "without_ms2")) return(rows[rows$library_entry_count == 0L, , drop = FALSE])
      rows
    })

    shiny::observe({
      rows <- coverage()
      n_all <- nrow(rows)
      n_with <- sum(rows$library_entry_count > 0L)
      n_without <- sum(rows$library_entry_count == 0L)
      choices <- stats::setNames(
        c("all", "with_ms2", "without_ms2"),
        c(
          paste0("All (", n_all, ")"),
          paste0("With MS2 (", n_with, ")"),
          paste0("Without MS2 (", n_without, ")")
        )
      )
      shiny::updateRadioButtons(
        session, "library_status_filter",
        choices = choices,
        selected = shiny::isolate(input$library_status_filter %||% "all"),
        inline = TRUE
      )
    })

    output$page <- shiny::renderUI({
      snapshot <- project()
      if (is.null(snapshot)) return(library_empty_ui(ns))
      library_workspace_ui(ns, snapshot)
    })

    output$summary_cards <- shiny::renderUI({
      library_summary_cards(library_summary(project()$root))
    })

    coverage_view <- shiny::reactive({
      library_browse_table(filtered_coverage())
    })

    output$compound_table <- DT::renderDT({
      rows <- filtered_coverage()
      default_idx <- if (!nrow(rows)) integer() else {
        with_hits <- which(rows$library_entry_count > 0L)
        if (length(with_hits)) with_hits[[1L]] else 1L
      }
      library_browse_datatable(coverage_view(), selected = default_idx)
    }, server = FALSE)

    selected_compound <- shiny::reactive({
      rows <- filtered_coverage()
      if (!nrow(rows)) return(NULL)
      selected <- input$compound_table_rows_selected %||% integer()
      if (length(selected) && selected[[1L]] <= nrow(rows)) return(rows[selected[[1L]], , drop = FALSE])
      with_hits <- which(rows$library_entry_count > 0L)
      rows[if (length(with_hits)) with_hits[[1L]] else 1L, , drop = FALSE]
    })

    selected_entries <- shiny::reactive({
      row <- selected_compound()
      if (is.null(row)) return(data.frame())
      library_entries(project()$root, row$compound_id[[1L]])
    })

    output$compound_detail <- shiny::renderUI({
      compound <- selected_compound()
      if (is.null(compound)) return(shiny::div(class = "raw-detail-empty", "Select a row in the metabolite table."))
      library_compound_detail_ui(ns, compound, selected_entries())
    })

    selected_library_entry <- shiny::reactive({
      rows <- selected_entries()
      shiny::req(nrow(rows))
      spectrum_id <- input$library_spectrum_id %||% rows$library_spectrum_id[[1L]]
      row <- rows[rows$library_spectrum_id == spectrum_id, , drop = FALSE]
      if (!nrow(row)) rows[1L, , drop = FALSE] else row
    })

    output$spectrum_metadata <- shiny::renderUI({
      row <- selected_library_entry()
      shiny::div(
        class = "library-spectrum-metadata",
        library_metadata_item("Entry ID", row$library_entry_id[[1L]]),
        library_metadata_item("Spectrum ID", row$library_spectrum_id[[1L]]),
        library_metadata_item("Precursor", round(row$observed_precursor_mz[[1L]], 6)),
        library_metadata_item("RT", paste0(round(library_entry_rt(row), 3), " min")),
        library_metadata_item("Collision energy", if (is.finite(row$collision_energy[[1L]])) row$collision_energy[[1L]] else "—"),
        library_metadata_item("Source MS2", row$source_spectrum_count[[1L]]),
        library_metadata_item("Peaks", row$peak_count[[1L]]),
        library_metadata_item("QC", row$qc_status[[1L]]),
        library_metadata_item("Committed", row$committed_at[[1L]])
      )
    })

    output$library_spectrum_plot <- plotly::renderPlotly({
      row <- selected_library_entry()
      peaks <- library_spectrum_peaks(project()$root, row$library_spectrum_id[[1L]])
      library_stick_plot(peaks, row$library_spectrum_id[[1L]])
    })

    output$download_library_bundle <- shiny::downloadHandler(
      filename = function() paste0("metaLibForge_library_", format(Sys.Date(), "%Y%m%d"), ".zip"),
      contentType = "application/zip",
      content = function(file) export_library_bundle(project()$root, file)
    )

    output$download_compound_coverage <- shiny::downloadHandler(
      filename = function() paste0("compound_coverage_", format(Sys.Date(), "%Y%m%d"), ".csv"),
      contentType = "text/csv",
      content = function(file) {
        rows <- coverage()
        rows$coverage_label <- vapply(rows$coverage_status, library_coverage_label, character(1L))
        utils::write.csv(rows, file, row.names = FALSE, na = "")
      }
    )
  })
}

library_empty_ui <- function(ns = NULL) {
  module_empty_project_ui(
    "book-open",
    "Open a Project first",
    "The Library page is for browsing spectra and exporting.",
    ns = ns
  )
}

library_workspace_ui <- function(ns, snapshot) {
  shiny::tagList(
    shiny::div(
      class = "page-heading library-heading",
      shiny::div(shiny::h1("Library"), shiny::p("Browse and export the committed spectral library.")),
      shiny::div(class = "project-status active", shiny::icon("folder-open"), shiny::span(snapshot$project$name[[1L]]))
    ),
    shiny::uiOutput(ns("summary_cards")),
    bslib::navset_card_tab(
      id = ns("library_tabs"),
      bslib::nav_panel(
        "Browse Library",
        shiny::div(class = "library-tab-content",
          bslib::layout_columns(
            col_widths = c(5, 7),
            bslib::card(
              bslib::card_header("All Metabolites"),
              bslib::card_body(
                shiny::div(
                  class = "review-filter-bar mb-2",
                  shiny::radioButtons(
                    ns("library_status_filter"), NULL,
                    choices = c("All" = "all", "With MS2" = "with_ms2", "Without MS2" = "without_ms2"),
                    selected = "all", inline = TRUE
                  )
                ),
                DT::dataTableOutput(ns("compound_table"))
              )
            ),
            bslib::card(bslib::card_header("Selected Metabolite & Spectrum"), bslib::card_body(shiny::uiOutput(ns("compound_detail"))))
          )
        )
      ),
      bslib::nav_panel(
        "Export",
        shiny::div(class = "library-tab-content library-export-panel",
          shiny::h4("Export the committed spectral library"),
          shiny::p("The ZIP contains compound_coverage.csv, library_entries.csv, MSP, and MGF. compound_coverage.csv covers every committed metabolite, including entries that still have no MS2."),
          shiny::div(class = "inline-alert warning", shiny::icon("circle-info"), "Export does not keep only metabolites with spectra. Metabolites without MS2 still appear in compound_coverage.csv."),
          shiny::downloadButton(ns("download_library_bundle"), "Download full Library ZIP", class = "btn-primary"),
          shiny::downloadButton(ns("download_compound_coverage"), "Download coverage CSV only", class = "btn-outline-secondary")
        )
      )
    )
  )
}

library_summary_cards <- function(summary) {
  shiny::div(
    class = "library-summary-grid",
    raw_summary_card("Committed metabolites", summary$compounds, "flask"),
    raw_summary_card("With MS2", summary$compounds_in_library, "circle-check", "success"),
    raw_summary_card(
      "Without MS2", summary$compounds_without_library_spectrum, "circle-exclamation",
      if (summary$compounds_without_library_spectrum) "warning" else NULL
    ),
    raw_summary_card("Library ions", summary$entries, "book"),
    raw_summary_card("Library spectra", summary$spectra, "layer-group")
  )
}

library_browse_blank <- function(x) {
  if (is.null(x)) return("—")
  x <- as.character(x)
  ifelse(is.na(x) | !nzchar(trimws(x)), "—", x)
}

library_browse_datatable <- function(view, selected = integer()) {
  if (identical(names(view), "Status")) {
    return(DT::datatable(view, rownames = FALSE, options = list(dom = "t")))
  }
  sel_spec <- if (length(selected)) list(mode = "single", selected = selected[[1L]], target = "row") else "single"
  DT::datatable(
    view, rownames = FALSE, selection = sel_spec, filter = "top", class = "compact stripe hover",
    options = list(
      paging = FALSE,
      scrollY = "60vh",
      scrollX = TRUE,
      scrollCollapse = FALSE,
      order = list(list(1, "asc"))
    )
  )
}

library_browse_table <- function(rows) {
  if (is.null(rows) || !nrow(rows)) {
    return(data.frame(Status = "This project has no committed Compound yet.", check.names = FALSE))
  }
  data.frame(
    Status = ifelse(rows$library_entry_count > 0, "With MS2", "Without MS2"),
    `Uploaded name` = coalesce_uploaded_name(rows$uploaded_name, rows$preferred_name),
    `Confirmed name` = rows$preferred_name,
    Superclass = library_browse_blank(rows$superclass),
    Class = library_browse_blank(rows$class),
    `Library ions` = rows$library_entry_count,
    `Library spectra` = rows$library_spectrum_count,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

library_compound_detail_ui <- function(ns, compound, entries) {
  identity <- shiny::div(
    class = "library-compound-metadata",
    library_metadata_item("Uploaded name", coalesce_uploaded_name(compound$uploaded_name[[1L]], compound$preferred_name[[1L]])),
    library_metadata_item("Confirmed name", compound$preferred_name[[1L]]),
    library_metadata_item("Compound ID", compound$compound_id[[1L]]),
    library_metadata_item("Formula", compound$molecular_formula[[1L]]),
    library_metadata_item("Exact mass", compound$monoisotopic_mass[[1L]]),
    library_metadata_item("Superclass", compound$superclass[[1L]]),
    library_metadata_item("Class", compound$class[[1L]]),
    library_metadata_item("CAS", compound$cas_id[[1L]]),
    library_metadata_item("PubChem", compound$pubchem_cid[[1L]]),
    library_metadata_item("InChIKey", compound$inchikey[[1L]])
  )
  if (!nrow(entries)) {
    return(shiny::tagList(
      identity,
      shiny::div(
        class = "library-missing-spectrum",
        shiny::icon("circle-exclamation"),
        shiny::div(
          shiny::strong("No MS2"),
          shiny::p(library_missing_reason(compound$coverage_status[[1L]]))
        )
      )
    ))
  }
  ions <- unique(entries[, c("ion_mode", "adduct"), drop = FALSE])
  ion_items <- lapply(seq_len(nrow(ions)), function(i) {
    mode <- if (identical(ions$ion_mode[[i]], "positive")) "ESI+" else "ESI-"
    n <- sum(entries$ion_mode == ions$ion_mode[[i]] & entries$adduct == ions$adduct[[i]])
    shiny::div(
      class = "library-committed-ion",
      shiny::strong(ions$adduct[[i]]),
      shiny::span(paste0(mode, " · ", n, " spectra"))
    )
  })
  choices <- stats::setNames(
    entries$library_spectrum_id,
    vapply(seq_len(nrow(entries)), function(i) {
      library_spectrum_choice_label(entries[i, , drop = FALSE])
    }, character(1L))
  )
  shiny::tagList(
    identity,
    shiny::div(class = "library-committed-ions", shiny::h5("Library ions"), ion_items),
    shiny::selectInput(ns("library_spectrum_id"), "Library spectrum", choices = choices),
    shiny::uiOutput(ns("spectrum_metadata")),
    plotly::plotlyOutput(ns("library_spectrum_plot"), height = "360px")
  )
}

library_committable_run_ids <- function(rows) {
  if (is.null(rows) || !nrow(rows) || !"review_status" %in% names(rows)) return(character())
  rows$ms2_processing_run_id[rows$review_status == "approved" & is.na(rows$library_entry_id)]
}

library_metadata_item <- function(label, value) {
  if (length(value) == 0L || is.na(value) || !nzchar(as.character(value))) value <- "—"
  shiny::div(shiny::span(label), shiny::strong(value))
}

library_spectrum_choice_label <- function(row) {
  mode <- if (identical(row$ion_mode[[1L]], "positive")) "ESI+" else "ESI-"
  ce <- row$collision_energy[[1L]]
  ce_label <- if (is.finite(ce)) paste0("CE ", format(ce, trim = TRUE)) else "CE —"
  rt <- library_entry_rt(row)
  rt_label <- if (is.finite(rt)) paste0("RT ", round(rt, 3)) else "RT —"
  paste0(mode, " · ", row$adduct[[1L]], " · ", ce_label, " · ", rt_label, " · ", row$spectrum_type[[1L]])
}

library_missing_reason <- function(status) {
  reasons <- c(
    no_ion_target = "No collectable Ion Target has been generated yet.",
    no_raw_mapping = "Ion Targets exist, but no raw file is mapped to this metabolite.",
    no_eic_found = "Ion Targets exist, but no passing EIC was found in the current raw data.",
    eic_candidate_not_accepted = "Candidate EICs exist, but no acceptable peak was found.",
    accepted_eic_without_ms2 = "EIC is confirmed, but no linked MS2 spectrum.",
    accepted_ms2_not_processed = "Source MS2 is present, but MS2 Processing has not finished.",
    processed_pending_review = "Processing finished, not yet approved in MS2 Processing.",
    processing_excluded = "The processing result was excluded manually; the metabolite remains in the coverage table and no-spectrum export.",
    approved_pending_commit = "Processing result approved, waiting to be committed."
  )
  unname(reasons[[status]] %||% "There are no committed library spectra.")
}

library_stick_plot <- function(peaks, spectrum_id) {
  if (!nrow(peaks)) return(plotly::layout(plotly::plot_ly(), annotations = list(list(text = "Spectrum has no peaks", showarrow = FALSE))))
  intensity <- if ("intensity" %in% names(peaks)) peaks$intensity else peaks$relative_intensity
  peaks$formula_label <- ifelse(is.na(peaks$fragment_formula), "", peaks$fragment_formula)
  maximum <- max(intensity, na.rm = TRUE)
  peaks$relative_intensity <- if (is.finite(maximum) && maximum > 0) 100 * intensity / maximum else 0
  hover <- paste0(
    "m/z ", format(round(peaks$mz, 5), trim = TRUE), "<br>Relative intensity ", round(peaks$relative_intensity, 1), "%",
    ifelse(nzchar(peaks$formula_label), paste0("<br>Formula ", peaks$formula_label), "")
  )
  labels <- peaks[nzchar(peaks$formula_label), , drop = FALSE]
  if (nrow(labels)) {
    labels <- head(labels[order(labels$relative_intensity, decreasing = TRUE), , drop = FALSE], 12L)
    labels$label <- labels$formula_label
  } else {
    labels <- NULL
  }
  ms2_centroid_stick_plot(peaks$mz, intensity, hover = hover, labels = labels, title = spectrum_id)
}
