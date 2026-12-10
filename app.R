# DaviGherbivores Analysis – the app itself. Start it with Start_here.R.
suppressPackageStartupMessages({
  library(shiny); library(ggplot2); library(dplyr); library(tidyr); library(readr); library(readxl)
})
options(shiny.maxRequestSize = 300 * 1024^2)   # satellite images (.tif) can be large
for (f in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) source(f, local = FALSE)
PLUGINS <- load_plugins("plugins")

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body{background:#eef1ea;color:#1f2a1d}
    h2.dg{font-weight:800;margin:14px 0 4px}
    h2.dg span{color:#b5761b}
    .well{background:#fbfcf8;border-color:#d3d9cb}
    .need{padding:18px;border:1px dashed #b9c2ad;border-radius:10px;color:#5d6b58;background:#fbfcf8}
    .dl{margin:10px 0 24px}.dl .btn{margin-right:6px}
    .nav-tabs>li>a{color:#2f5d3a}
    table{background:#fbfcf8}
  "))),
  tags$h2(class = "dg", HTML("DaviG<span>herbivores</span> Analysis")),
  p(style = "color:#5d6b58", "Add files exported from the app. Each tab is one analysis; tabs fill in when the data they need is loaded."),
  sidebarLayout(
    sidebarPanel(width = 3,
      fileInput("files", "Add data files (CSV, Excel, Mendeley .bib or NDVI .tif)", multiple = TRUE, accept = c(".csv", ".xlsx", ".xls", ".bib", ".txt", ".tif", ".tiff")),
      helpText("Use the app's Export CSV, Availability sheet and Phenology sheet. Your own Excel sheets in the same layout work too. You can add several files."),
      uiOutput("loaded"),
      selectInput("site", "Site", choices = c("All sites" = "ALL")),
      selectInput("season", "Season", choices = c("All seasons" = "ALL")),
      actionButton("clear", "Remove all files"),
      hr(),
      helpText(paste0(length(PLUGINS), " analyses loaded from the plugins folder."))
    ),
    mainPanel(width = 9,
      do.call(tabsetPanel, c(list(id = "tabs"),
        lapply(PLUGINS, function(p) tabPanel(p$title, value = p$id, br(), p$ui(p$id)))))
    )
  )
)

server <- function(input, output, session) {
  store <- reactiveVal(empty_data())
  loaded_keys <- reactiveVal(character())   # files already added (name + size), so the same file is not counted twice

  observeEvent(input$files, {
    d <- store()
    for (i in seq_len(nrow(input$files))) {
      nm <- input$files$name[i]
      key <- paste(nm, input$files$size[i])
      if (key %in% isolate(loaded_keys())) {
        showNotification(paste0(nm, ": already loaded, skipped."), type = "warning", duration = 6)
        next
      }
      res <- tryCatch(read_dg_file(input$files$datapath[i], nm), error = function(e) e)
      if (inherits(res, "error")) {
        showNotification(paste0(nm, ": ", conditionMessage(res)), type = "error", duration = 12)
      } else {
        d <- merge_data(d, res)
        loaded_keys(c(isolate(loaded_keys()), key))
        showNotification(paste0(nm, ": ", describe_data(res)), type = "message", duration = 6)
      }
    }
    store(harmonize_sites(d))
  })
  observeEvent(input$clear, { store(empty_data()); loaded_keys(character()) })

  observe({
    d <- store()
    vals <- function(col) sort(unique(na.omit(unlist(lapply(d, function(x) if (nrow(x) && col %in% names(x)) as.character(x[[col]]))))))
    updateSelectInput(session, "site", choices = c("All sites" = "ALL", vals("site")), selected = isolate(input$site))
    updateSelectInput(session, "season", choices = c("All seasons" = "ALL", vals("season")), selected = isolate(input$season))
  })

  filtered <- reactive({
    d <- store()
    out <- lapply(d, function(x) {
      if (!nrow(x) || !"site" %in% names(x)) return(x)   # the species knowledge sheet applies to all sites and seasons
      if (!identical(input$site, "ALL")) x <- x[x$site %in% input$site, , drop = FALSE]
      if (!identical(input$season, "ALL") && "season" %in% names(x)) x <- x[x$season %in% input$season, , drop = FALSE]
      x
    })
    out
  })

  output$loaded <- renderUI({
    d <- store()
    if (!any(vapply(d, nrow, 0L) > 0)) return(p(style = "color:#5d6b58", "No files yet."))
    tags$ul(style = "padding-left:18px",
      if (nrow(d$plants)) tags$li(nrow(d$plants), " plant records"),
      if (nrow(d$avail)) tags$li(nrow(d$avail), " availability rows"),
      if (nrow(d$phen)) tags$li(nrow(d$phen), " phenology observations"),
      if (nrow(d$signs)) tags$li(nrow(d$signs), " animal signs"),
      if (nrow(d$lab)) tags$li(nrow(d$lab), " lab measurements"),
      if (nrow(d$morph)) tags$li(nrow(d$morph), " morphology measurements"),
      if (nrow(d$know)) tags$li(nrow(d$know), " species in the knowledge sheet"),
      if (nrow(d$bib)) tags$li(nrow(d$bib), " references (Mendeley / BibTeX)"),
      if (nrow(d$cams)) tags$li(nrow(d$cams), " camera-trap rows"),
      if (nrow(d$ndvi)) tags$li(nrow(d$ndvi), " NDVI points (satellite)"),
      if (nrow(d$rasters)) tags$li(nrow(d$rasters), " NDVI map image(s) (.tif)"))
  })

  for (p in PLUGINS) local({
    pp <- p
    tryCatch(pp$server(pp$id, filtered),
      error = function(e) message("Plugin ", pp$id, " failed: ", conditionMessage(e)))
  })
}

shinyApp(ui, server)
