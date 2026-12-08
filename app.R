options(shiny.autoreload = TRUE)
options(shiny.maxRequestSize = 10 * 1024^3)

app_root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
options(mlb.app_root = app_root)

r_files <- list.files(file.path(app_root, "R"), pattern = "\\.[Rr]$", full.names = TRUE)
invisible(lapply(sort(r_files), source, local = FALSE, encoding = "UTF-8"))

future::plan(future::multisession, workers = 1L)
shiny::onStop(function() future::plan(future::sequential))

shiny::shinyApp(ui = app_ui(), server = app_server)
