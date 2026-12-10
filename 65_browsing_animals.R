plugin <- list(
  id = "animals", title = "Browsing and animals", order = 65,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("Links browsing to the animals using the same plots: are plots with more animal signs, or more camera-trap visits, browsed more heavily?",
        "Needs browsing data (Availability sheet or plant records) and animal signs and/or camera-trap detections with", tags$b("plot numbers"), "for the same sites."),
      fluidRow(
        column(4, radioButtons(ns("source"), "Animal data",
                               c("Animal signs (dung, tracks, ...)" = "signs", "Camera traps (events per 100 trap-nights)" = "cams")),
                  radioButtons(ns("basis"), "Browsing data",
                               c("Availability sheet (shoots)" = "avail", "Plant records: count plants" = "plants", "Plant records: count shoots" = "shoots"))),
        column(4, radioButtons(ns("view"), "Show",
                               c("Browsing against animal activity, plot by plot" = "scatter",
                                 "Which animals go with browsing" = "byanimal",
                                 "Browsing by height: plots with and without an animal" = "height"))),
        column(4, uiOutput(ns("animal_ui")),
                  numericInput(ns("gap"), "Camera: photos of the same species within this many minutes = one event", 30, min = 1, step = 5))),
      uiOutput(ns("figui")),
      fig_editor(ns),
      words_box(ns),
      tableOutput(ns("tab")),
      h4("Statistical test"),
      verbatimTextOutput(ns("test")),
      dl_buttons(ns))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    observe({
      d <- data()
      if (!nrow(d$avail) && nrow(d$plants) && isolate(input$basis) == "avail") updateRadioButtons(session, "basis", selected = "plants")
      if (!nrow(d$signs) && nrow(d$cams) && isolate(input$source) == "signs") updateRadioButtons(session, "source", selected = "cams")
    })
    browse <- reactive({
      b <- an_browse(data(), input$basis)
      validate(need(nrow(b) > 0, "Load browsing data with plot numbers: an Availability sheet / utilization table with a 'plot' column, or an Export CSV with plant records."))
      b
    })
    idx <- reactive({
      d <- data()
      if (input$source == "signs") {
        validate(need(nrow(d$signs) > 0, "Load animal signs: the field app's Export CSV (with sign records) or a Signs sheet (templates folder)."))
        s <- an_signs(d$signs); validate(need(nrow(s) > 0, "The sign records have no plot numbers, so they can't be linked to browsing."))
        s$value <- s$count; s
      } else {
        validate(need(nrow(d$cams) > 0, "Load camera-trap detections: the field app's 'Export detections CSV' (Cameras tab) or a Camera sheet (templates folder)."))
        ce <- an_cam_events(d$cams, max(1, input$gap)); cp <- an_cam_plot(ce)
        validate(need(nrow(cp) > 0, "No camera events with plot numbers yet."))
        cp$value <- cp$rai; cp
      }
    })
    linked <- reactive({
      b <- browse(); i <- idx()
      validate(need(any(unique(b$plot) %in% unique(i$plot)),
                    paste0("No plot is found in both the browsing data and the animal data. Check that the site names start with the same word (e.g. 'Makuyuni') and that plot numbers are written the same way. ",
                           "Browsing plots look like: ", paste(head(unique(b$plot), 3), collapse = ", "), ". Animal plots look like: ", paste(head(unique(i$plot), 3), collapse = ", "), ".")))
      list(b = b, i = i)
    })
    unit_lab <- reactive(if (input$source == "signs") "signs counted" else "events per 100 trap-nights")
    output$animal_ui <- renderUI({
      an <- tryCatch(sort(unique(idx()$animal)), error = function(e) character(0))
      cur <- isolate(input$animal)
      selectInput(session$ns("animal"), "Animal", c("All animals", an), selected = if (!is.null(cur) && cur %in% c("All animals", an)) cur else "All animals")
    })
    animal <- reactive(if (is.null(input$animal)) "All animals" else input$animal)
    pt <- reactive({ l <- linked(); p <- an_plot_table(l$b, l$i, animal(), "value")
      validate(need(nrow(p) > 0, "No plots with both browsing and animal data.")); p })
    ba <- reactive({ l <- linked(); an_by_animal(l$b, l$i, "value") })

    tab <- reactive({
      switch(input$view,
        scatter = { p <- pt()
          data.frame(Site = p$site, Plot = p$plotid, Records = p$records, Available = p$a, Browsed = p$u, `% browsed` = pct_lab(p$rate),
                     check.names = FALSE, setNames(list(round(p$index, 2)), paste0(animal(), ": ", unit_lab()))) },
        byanimal = { r <- ba(); validate(need(nrow(r) > 0, "Not enough plots per animal."))
          data.frame(Animal = r$animal, Plots = r$plots, `Plots where recorded` = r$plots_present, Total = round(r$total, 1),
                     `% browsed where recorded` = pct_lab(r$browse_present), `% browsed where not recorded` = pct_lab(r$browse_absent),
                     `Spearman rho` = round(r$rho, 2), p = fmt_p(r$p), `p (adjusted, BH)` = fmt_p(r$p_adj), check.names = FALSE) },
        height = { validate(need(animal() != "All animals", "Choose one animal (top right) to compare plots with and without it."))
          h <- an_height(linked()$b, pt(), animal()); validate(need(nrow(h) > 0, "No height classes in the browsing data."))
          data.frame(Plots = h$group, `Height class (cm)` = as.character(h$height_class), Available = h$a, Browsed = h$u,
                     `% browsed` = pct_lab(h$rate), `95% CI` = paste0(pct_lab(h$lo), " – ", pct_lab(h$hi)), check.names = FALSE) })
    })
    output$tab <- renderTable({ t <- tab(); t[] <- lapply(t, function(v) if (is.numeric(v) && all(is.na(v) | v == round(v))) as.integer(v) else v); t })

    fig <- reactive({
      switch(input$view,
        scatter = { p <- pt(); ms <- length(unique(p$site)) > 1
          g <- ggplot(p, aes(x = index, y = rate)) +
            geom_smooth(aes(weight = a), method = "glm", method.args = list(family = quasibinomial), formula = y ~ log1p(x),
                        colour = DG_GREEN, fill = "#cfdcc8", se = TRUE)
          g <- g + (if (ms) geom_point(aes(size = a, colour = site), alpha = 0.8) else geom_point(aes(size = a), colour = DG_OCHRE, alpha = 0.8)) +
            scale_size_area(max_size = 7, name = if (input$basis == "plants") "Plants" else "Shoots") +
            scale_y_continuous(labels = pct_axis, limits = c(0, 1)) +
            labs(x = paste0(animal(), ": ", unit_lab(), " per plot"), y = "% browsed in the plot", colour = "Site") + theme_dg()
          if (max(p$index) > 20 * max(1, stats::median(p$index[p$index > 0]))) g <- g + scale_x_continuous(trans = "log1p")
          g },
        byanimal = { r <- ba(); r <- r[!is.na(r$rho), ]
          validate(need(nrow(r) > 0, "Each animal needs to be recorded in at least 3 plots to calculate a correlation."))
          r$animal <- factor(r$animal, levels = r$animal[order(r$rho)])
          r$sig <- ifelse(!is.na(r$p_adj) & r$p_adj < 0.05, "p < 0.05 (adjusted)", "not significant")
          ggplot(r, aes(x = rho, y = animal, fill = sig)) + geom_col() + geom_vline(xintercept = 0) +
            scale_fill_manual(values = c("p < 0.05 (adjusted)" = DG_GREEN, "not significant" = "#b8c2b0"), name = NULL) +
            scale_x_continuous(limits = c(-1, 1)) +
            labs(x = "Spearman correlation with % browsed (across plots)", y = NULL) + theme_dg() + theme(legend.position = "bottom") },
        height = { validate(need(animal() != "All animals", "Choose one animal (top right) to compare plots with and without it."))
          h <- an_height(linked()$b, pt(), animal()); validate(need(nrow(h) > 0, "No height classes in the browsing data."))
          ggplot(h, aes(x = height_class, y = rate, colour = group, group = group)) +
            geom_line(linewidth = 1, position = position_dodge(0.25)) + geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(0.25)) +
            scale_colour_manual(values = setNames(c(DG_OCHRE, "#7a8a75"), c(paste(animal(), "present"), paste(animal(), "not recorded"))), name = NULL) +
            scale_y_continuous(labels = pct_axis, limits = c(0, NA)) +
            labs(x = "Height class (cm)", y = "% browsed (95% CI)") + theme_dg() + theme(legend.position = "bottom") })
    })
    output$figui <- renderUI({
      h <- if (input$view == "byanimal") max(320, 30 * tryCatch(nrow(ba()), error = function(e) 8) + 120) else 430
      plotOutput(session$ns("fig"), height = paste0(h, "px"))
    })

    output$test <- renderPrint({
      l <- linked()
      if (input$view == "byanimal") {
        r <- ba(); cat("Spearman correlation between each animal's", unit_lab(), "per plot and % browsed per plot.\n")
        cat("p-values adjusted for testing several animals (Benjamini-Hochberg). Animals recorded in fewer than 3 plots are not tested.\n")
        return(invisible())
      }
      t <- an_test(l$b, pt())
      if (is.null(t)) return(cat("Not enough plots (at least 4) or no variation in the animal index.\n"))
      cmp_print(paste0("Browsing increases or decreases with ", animal(), " (", unit_lab(), ", log(x + 1))"), t$lrt)
      cat("Spearman correlation across ", t$n, " plots: rho = ", round(t$rho, 2), ", p ", fmt_p(t$rho_p, eq = TRUE), "\n", sep = "")
      if (input$view == "height") {
        y <- merge(l$b[!is.na(l$b$height_class) & l$b$height_class != "", ], pt()[, c("plot", "index")], by = "plot"); y$pres <- factor(y$index > 0)
        if (length(unique(y$pres)) == 2 && length(unique(y$height_class)) >= 2)
          cmp_print("Vertical pattern differs between plots with and without this animal (presence x height class)",
                    cmp_lrt(cbind(u, nu) ~ pres + height_class, cbind(u, nu) ~ pres * height_class, y))
      }
    })

    words <- reactive({
      l <- linked(); out <- character(0); esc <- function(v) htmltools::htmlEscape(v)
      src <- if (input$source == "signs") "animal signs" else "camera-trap events"
      p <- pt(); t <- an_test(l$b, p); an <- animal()
      s <- sprintf("Browsing and %s could be linked in %d plots%s.", src, nrow(p),
                   if (length(unique(p$site)) > 1) paste0(" at ", w_and(esc(unique(p$site)))) else "")
      if (!is.null(t)) {
        st <- cmp_stat(t$lrt); dir <- if (is.finite(t$slope) && t$slope > 0) "increased" else "decreased"
        what <- if (an == "All animals") paste("the total number of", if (input$source == "signs") "signs" else "camera events (per 100 trap-nights)")
                else paste0(if (input$source == "signs") "signs of " else "camera events of ", esc(an))
        if (!is.null(st)) s <- paste(s, if (st$p < 0.05) sprintf("The proportion browsed %s significantly with %s in the plot (%s; Spearman's ρ = %.2f).", dir, what, st$txt, t$rho)
                                     else sprintf("The proportion browsed was not significantly related to %s in the plot (%s; Spearman's ρ = %.2f).", what, st$txt, t$rho))
      }
      out <- c(out, s)
      r <- tryCatch(ba(), error = function(e) data.frame())
      if (nrow(r)) {
        sig <- r[!is.na(r$p_adj) & r$p_adj < 0.05, ]
        pos <- sig[sig$rho > 0, ]; neg <- sig[sig$rho < 0, ]
        s <- if (nrow(pos)) sprintf("Animals whose %s went together with heavier browsing: %s.", if (input$source == "signs") "signs" else "visits",
                                    w_and(sprintf("%s (ρ = %.2f; %s of %s browsed where recorded, %s where not)", esc(pos$animal), pos$rho, pct_lab(pos$browse_present), if (input$basis == "plants") "plants" else "shoots", pct_lab(pos$browse_absent))))
             else "No single animal's activity was significantly correlated with browsing after adjusting for testing several animals."
        if (nrow(neg)) s <- paste(s, sprintf("Negatively related: %s.", w_and(sprintf("%s (ρ = %.2f)", esc(neg$animal), neg$rho))))
        few <- r$animal[r$plots_present < 3]
        if (length(few)) s <- paste(s, sprintf("Recorded in too few plots to test: %s.", w_and(esc(few))))
        out <- c(out, s)
      }
      if (input$view == "height" && an != "All animals") {
        h <- an_height(l$b, p, an)
        pk <- function(g) { z <- h[h$group == g, ]; if (!nrow(z)) return(NULL); sprintf("%s cm (%s)", z$height_class[which.max(z$rate)], pct_lab(max(z$rate))) }
        a1 <- pk(paste(an, "present")); a0 <- pk(paste(an, "not recorded"))
        if (!is.null(a1) && !is.null(a0)) out <- c(out, sprintf("In plots where %s was recorded, browsing peaked at %s; in plots without it, at %s.", esc(an), a1, a0))
      }
      out <- c(out, paste0("<span style='color:#5d6b58'>Signs and camera visits show where animals were, not which animal ate a given shoot; a correlation is consistent with that animal causing the browsing but does not prove it.",
                           if (input$source == "signs") " Plots in a site where signs were surveyed but none were found count as 0 signs." else "", "</span>"))
      out
    })
    render_words(output, "browsing_animals", words)
    register_downloads(output, "browsing_animals", tab, fig, 8, 5.5, input = input)
  })
)
