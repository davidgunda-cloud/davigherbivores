plugin <- list(
  id = "report", title = "Word report", order = 90,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("One click: a Word document with the figure, the results table and the 'Results in words' text of every tab that has data,",
        "using the data, filters and figure settings you have chosen in the other tabs."),
      p(class = "help-block", "Tip: open each tab you want in the report once before downloading, and set its options (e.g. split by habitat).",
        "Figures use the sizes and styles from each tab's 'Edit and download this figure' panel."),
      fluidRow(
        column(6, textInput(ns("title"), "Report title", "DaviGherbivores analysis report")),
        column(6, textInput(ns("author"), "Author", "D.M. Gunda"))),
      checkboxGroupInput(ns("parts"), "Include", inline = TRUE,
                         c("Figures" = "fig", "Results in words" = "words", "Tables" = "tab"), selected = c("fig", "words", "tab")),
      numericInput(ns("maxrows"), "Longest table to include (rows)", 60, min = 5, max = 1000, step = 5),
      downloadButton(ns("dl"), "Download Word report (.docx)"),
      uiOutput(ns("note")))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    SECTIONS <- c(overview = "Overview of the data", species_preference = "Species preference (Jacobs' index)",
                  height_classes = "Browsing by height class", phenology = "Phenology", sites_seasons = "Sites and seasons",
                  parts_eaten = "Plant parts eaten", animal_signs = "Animal signs", browsing_animals = "Browsing and animals (signs and camera traps)", plant_traits = "Plant traits of browsed and unbrowsed plants",
                  objective3_traits = "Nutritional quality and morphology of preferred species",
                  countries = "Tanzania vs Hungary comparison", maps_ndvi = "Maps and satellite greenness (NDVI)")
    output$note <- renderUI({
      if (!requireNamespace("officer", quietly = TRUE))
        p(style = "color:#9b2c2c", "The 'officer' package is needed: run Start_here.R again, or install.packages(\"officer\").")
    })
    # "<i>Grewia</i> text" -> paragraph with italic species names
    para <- function(html) {
      x <- gsub("<(?![/a-zA-Z])", "&lt;", html, perl = TRUE)        # a real "<" (e.g. p < 0.001) is text, not a tag
      x <- gsub("<(?!/?i>)[^>]+>", "", x, perl = TRUE)              # keep only <i> ... </i>
      toks <- regmatches(x, gregexpr("<i>.*?</i>|[^<]+|<", x, perl = TRUE))[[1]]
      runs <- lapply(toks, function(b) {
        it <- startsWith(b, "<i>")
        b <- gsub("</?i>", "", b)
        b <- gsub("&amp;", "&", gsub("&gt;", ">", gsub("&lt;", "<", b)))
        officer::ftext(b, officer::fp_text(font.size = 11, italic = it, font.family = "Calibri"))
      })
      if (!length(runs)) runs <- list(officer::ftext(""))
      do.call(officer::fpar, runs)
    }
    output$dl <- downloadHandler(
      filename = function() paste0("DaviGherbivores_report_", Sys.Date(), ".docx"),
      content = function(file) tryCatch(build_report(file), error = function(e) {
        message("Word report error: ", conditionMessage(e))
        d <- officer::read_docx()
        d <- officer::body_add_par(d, "The report could not be built.")
        d <- officer::body_add_par(d, paste("Reason:", conditionMessage(e)))
        d <- officer::body_add_par(d, "Please send a screenshot of this page and of the RStudio Console.")
        print(d, target = file)
      }))
    build_report <- function(file) {
        validate(need(requireNamespace("officer", quietly = TRUE), "Install the officer package first (run Start_here.R)."))
        ud <- session$userData
        doc <- officer::read_docx()
        hd <- function(doc, txt, size, col = "2F5D3A") tryCatch(officer::body_add_fpar(doc, officer::fpar(officer::ftext(txt,
                officer::fp_text(font.size = size, bold = TRUE, color = col, font.family = "Calibri")))),
                error = function(e) officer::body_add_par(doc, txt))
        cap <- function(doc, txt) officer::body_add_fpar(doc, officer::fpar(officer::ftext(txt, officer::fp_text(font.size = 10, italic = TRUE, font.family = "Calibri"))))
        doc <- hd(doc, input$title, 20)
        doc <- officer::body_add_fpar(doc, officer::fpar(officer::ftext(paste0(input$author, " · ", format(Sys.Date(), "%d %B %Y")), officer::fp_text(font.size = 11, font.family = "Calibri"))))
        doc <- cap(doc, "Generated automatically by the DaviGherbivores Analysis app from the loaded data. Check all numbers and text before use.")
        n_done <- 0; k <- 0
        for (nm in names(SECTIONS)) {
          rp <- if (exists(paste0("rep_", nm), envir = ud, inherits = FALSE)) get(paste0("rep_", nm), envir = ud) else NULL
          wf <- if (exists(paste0("words_", nm), envir = ud, inherits = FALSE)) get(paste0("words_", nm), envir = ud) else NULL
          if (is.null(rp) && is.null(wf)) next
          g <- if ("fig" %in% input$parts && !is.null(rp)) tryCatch(isolate(rp$fig()), error = function(e) NULL) else NULL
          tb <- if ("tab" %in% input$parts && !is.null(rp)) tryCatch(isolate(as.data.frame(rp$tab())), error = function(e) NULL) else NULL
          wd <- if ("words" %in% input$parts && !is.null(wf)) tryCatch(isolate(wf()), error = function(e) NULL) else NULL
          if (is.null(g) && is.null(tb) && !length(wd)) next   # no data for this tab
          k <- k + 1
          doc0 <- doc
          doc <- tryCatch({
          doc <- hd(doc, paste0(k, ". ", SECTIONS[[nm]]), 14)
          if (length(wd)) for (w in wd) doc <- officer::body_add_fpar(doc, para(w))
          if (!is.null(g)) {
            png <- tempfile(fileext = ".png")
            sz <- c(min(rp$w, 6.5), min(rp$h, 8) * min(rp$w, 6.5) / rp$w)
            if (inherits(g$facet, "FacetWrap")) {          # many small panels: 3 per row, wrapped titles, taller page
              np <- tryCatch(nrow(ggplot2::ggplot_build(g)$layout$layout), error = function(e) 1)
              if (np > 6) {
                fr <- g$facet$params$free; sc <- if (isTRUE(fr$x) && isTRUE(fr$y)) "free" else if (isTRUE(fr$y)) "free_y" else if (isTRUE(fr$x)) "free_x" else "fixed"
                g <- tryCatch(g + ggplot2::facet_wrap(g$facet$params$facets, ncol = 3, scales = sc, labeller = ggplot2::label_wrap_gen(28)) +
                                ggplot2::theme(strip.text = ggplot2::element_text(size = 8), axis.text = ggplot2::element_text(size = 7)), error = function(e) g)
                sz <- c(6.5, min(9, 0.4 + 1.75 * ceiling(np / 3)))
              }
            }
            ok <- tryCatch({ ggplot2::ggsave(png, g, width = sz[1], height = sz[2], dpi = 200); TRUE }, error = function(e) FALSE)
            if (ok) {
              doc <- officer::body_add_img(doc, png, width = sz[1], height = sz[2])
              doc <- cap(doc, paste0("Figure ", k, ". ", SECTIONS[[nm]], ".")) }
          }
          if (!is.null(tb) && nrow(tb)) {
            tb[] <- lapply(tb, function(x) if (is.numeric(x)) { if (all(is.na(x) | x == round(x))) x else signif(x, 3) } else if (is.factor(x)) as.character(x) else x)
            nmz <- gsub("_", " ", names(tb)); nmz <- sub("^n ", "n, ", nmz); nmz <- sub("p value", "p-value", nmz)
            names(tb) <- paste0(toupper(substr(nmz, 1, 1)), substr(nmz, 2, nchar(nmz)))
            if (nrow(tb) > input$maxrows) {
              doc <- cap(doc, sprintf("Table %d. %s (first %d of %d rows; download the full table from the tab).", k, SECTIONS[[nm]], input$maxrows, nrow(tb)))
              tb <- tb[seq_len(input$maxrows), , drop = FALSE]
            } else doc <- cap(doc, sprintf("Table %d. %s.", k, SECTIONS[[nm]]))
            al <- unname(ifelse(vapply(tb, is.numeric, TRUE), "r", "l"))
            doc <- tryCatch(officer::body_add_table(doc, tb, style = "table_template", alignment = al),
                            error = function(e) officer::body_add_table(doc, tb, style = "table_template"))
          }
          doc
          }, error = function(e) cap(hd(doc0, paste0(k, ". ", SECTIONS[[nm]]), 14),
                                     paste0("This section could not be added (", conditionMessage(e), "). Please send this message to the developer.")))
          n_done <- n_done + 1
        }
        if (!n_done) doc <- cap(doc, "No tab had data to report. Load data files first.")
        print(doc, target = file)
    }
  })
)
