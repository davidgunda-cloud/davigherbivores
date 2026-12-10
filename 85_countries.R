plugin <- list(
  id = "countries", title = "Tanzania vs Hungary", order = 85,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("Compares browsing between the countries: overall browsing, preferred plant families (or genera / species), browsing by height class and plant parts eaten.",
        "Set the sidebar to", tags$b("All sites"), "so that both countries are included."),
      tags$details(open = NA, style = "margin: 4px 0 12px 0; padding: 8px 12px; background: #fafaf5; border: 1px solid #dde3d6; border-radius: 6px;",
        tags$summary(style = "cursor: pointer; font-weight: 600;", "Which country is each site in?"),
        p(class = "help-block", "Guessed from the site names. Change any that are wrong, or choose 'Leave out'."),
        uiOutput(ns("cmap_ui"))),
      fluidRow(
        column(4, radioButtons(ns("basis"), "Data used",
                               c("Availability sheet (shoots available / browsed)" = "avail",
                                 "Plant records: count plants" = "plants",
                                 "Plant records: count shoots" = "shoots"))),
        column(4, radioButtons(ns("view"), "Show",
                               c("Overall browsing" = "overall", "Preference by family / genus / species" = "taxa",
                                 "Browsing by height class" = "height", "Plant parts eaten" = "parts"))),
        column(4, selectInput(ns("level"), "Compare preference at the level of",
                              c("Family (needs the Species knowledge sheet)" = "family", "Genus" = "genus", "Species" = "species")),
                  numericInput(ns("minn"), "Only taxa recorded at least this many times", 3, min = 1, step = 1))),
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
      if (nrow(d$avail) && !nrow(d$plants) && isolate(input$basis) != "avail") updateRadioButtons(session, "basis", selected = "avail")
    })
    # no knowledge sheet with families: start at genus level
    observe({
      kn <- data()$know
      has_fam <- !is.null(kn) && nrow(kn) && "family" %in% names(kn) && any(!is.na(kn$family))
      if (!has_fam && isolate(input$level) == "family") updateSelectInput(session, "level", selected = "genus")
    })
    sites <- reactive({
      d <- data()
      s <- c(if (nrow(d$avail)) as.character(d$avail$site), if (nrow(d$plants)) as.character(d$plants$site))
      s[is.na(s) | s == ""] <- "Site not given"
      sort(unique(s))
    })
    output$cmap_ui <- renderUI({
      s <- sites()
      if (!length(s)) return(p(class = "help-block", "Load data first."))
      g <- country_guess(s); ch <- sort(unique(c("Tanzania", "Hungary", na.omit(g))))
      tagList(lapply(seq_along(s), function(i) {
        cur <- isolate(input[[paste0("cty_", i)]])
        sel <- if (!is.null(cur) && cur %in% c(ch, "Leave out")) cur else if (is.na(g[i])) "Leave out" else g[i]
        div(style = "display:inline-block; width: 260px; margin-right: 12px; vertical-align: top;",
            selectInput(session$ns(paste0("cty_", i)), s[i], c(ch, "Leave out"), selected = sel))
      }))
    })
    cmap <- reactive({
      s <- sites(); g <- country_guess(s)
      v <- vapply(seq_along(s), function(i) { x <- input[[paste0("cty_", i)]]; if (is.null(x)) { if (is.na(g[i])) "Leave out" else g[i] } else x }, "")
      setNames(v, s)
    })
    units <- reactive({
      d <- data()
      validate(need(nrow(d$avail) + nrow(d$plants) > 0, "Load an Availability sheet (or utilization table) or an Export CSV with plant records."))
      if (input$basis == "avail") validate(need(nrow(d$avail) > 0, "No Availability sheet loaded: choose Plant records."))
      if (input$basis != "avail") validate(need(nrow(d$plants) > 0, "No plant records loaded: choose Availability sheet."))
      x <- cmp_units(d, input$basis, cmap())
      validate(need(nrow(x) > 0, if (input$basis == "shoots") "These plant records have no shoot counts: choose 'count plants'." else "No records left: check the country of each site above."))
      validate(need(length(unique(x$country)) >= 2,
                    paste0("Only one country in the data (", paste(unique(x$country), collapse = ", "), "). Set the sidebar Site to 'All sites', load data from both countries, and check the country of each site above.")))
      x
    })
    COLS <- c(Tanzania = DG_OCHRE, Hungary = DG_GREEN)
    pal <- function(ct) { ct <- sort(unique(ct)); v <- unname(COLS[ct]); v[is.na(v)] <- c("#6b7f9e", "#9e6b8f", "#7a7a7a")[seq_len(sum(is.na(v)))]; setNames(v, ct) }
    unit <- reactive(if (input$basis == "plants") "plants" else "shoots")

    tab <- reactive({
      x <- units()
      switch(input$view,
        overall = { o <- cmp_overall(x)
          rbind(data.frame(Level = "Country", Country = o$country$country, Site = "All sites", Records = o$country$n, Available = o$country$a, Browsed = o$country$u,
                           `% browsed` = pct_lab(o$country$rate), `95% CI` = paste0(pct_lab(o$country$lo), " – ", pct_lab(o$country$hi)), check.names = FALSE),
                data.frame(Level = "Site", Country = o$site$country, Site = o$site$site, Records = o$site$n, Available = o$site$a, Browsed = o$site$u,
                           `% browsed` = pct_lab(o$site$rate), `95% CI` = paste0(pct_lab(o$site$lo), " – ", pct_lab(o$site$hi)), check.names = FALSE)) },
        taxa = { t <- cmp_taxa(x, input$level, data()$know, input$minn)
          data.frame(Taxon = t$taxon, Country = t$country, `In both countries` = ifelse(t$shared, "yes", ""), Records = t$records,
                     Available = t$a, Browsed = t$u, `Browse rate` = pct_lab(t$rate), `Share available` = pct_lab(t$p_avail),
                     `Share of use` = pct_lab(t$r_use), `Jacobs D` = round(t$D, 2), check.names = FALSE) },
        height = { h <- cmp_height(x)
          validate(need(nrow(h) > 0, "No height classes in these data (plant records need a height)."))
          data.frame(Country = h$country, `Height class (cm)` = as.character(h$height_class), Records = h$records, Available = h$a, Browsed = h$u,
                     `% browsed` = pct_lab(h$rate), `95% CI` = paste0(pct_lab(h$lo), " – ", pct_lab(h$hi)), check.names = FALSE) },
        parts = { pt <- cmp_parts(x)
          validate(need(nrow(pt) > 0, "No plant parts recorded for browsed plants in these data."))
          data.frame(Country = pt$country, Part = pt$part, `Browsing records with this part` = pt$records,
                     `All browsing records` = pt$browsing_records, Share = pct_lab(pt$share), check.names = FALSE) })
    })
    output$tab <- renderTable({ t <- tab(); t[] <- lapply(t, function(v) if (is.numeric(v) && all(is.na(v) | v == round(v))) as.integer(v) else v); t })

    fig <- reactive({
      x <- units(); u <- unit()
      switch(input$view,
        overall = { o <- cmp_overall(x); cc <- o$country; ss <- o$site
          cc$lab <- paste0(pct_lab(cc$rate), "\n", w_num(cc$u), " of ", w_num(cc$a))
          p <- ggplot(cc, aes(x = country, y = rate, fill = country)) +
            geom_col(width = 0.6, alpha = 0.9) +
            geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15) +
            geom_text(aes(y = hi, label = lab), vjust = -0.3, size = 3.8, lineheight = 0.9)
          if (any(table(ss$country) > 1))   # several sites in a country: show each site as a dot
            p <- p + geom_point(data = ss, aes(x = country, y = rate), inherit.aes = FALSE, shape = 21, fill = "white", size = 3,
                                position = position_jitter(width = 0.12, height = 0, seed = 1)) +
              ggrepel::geom_text_repel(data = ss, aes(x = country, y = rate, label = site), inherit.aes = FALSE, size = 3.2, seed = 1)
          p + scale_fill_manual(values = pal(cc$country), guide = "none") +
            scale_y_continuous(labels = pct_axis, limits = c(0, NA), expand = expansion(mult = c(0, 0.15))) +
            labs(x = NULL, y = paste0("% of ", u, " browsed (95% CI)"),
                 caption = paste("Sites:", paste(sprintf("%s – %s", cc$country, sapply(cc$country, function(k) paste(sub(paste0("\\s*\\(", k, "\\)$"), "", ss$site[ss$country == k]), collapse = ", "))), collapse = "; "))) +
            theme_dg() },
        taxa = { t <- cmp_taxa(x, input$level, data()$know, input$minn)
          validate(need(!(input$level == "family" && all(t$taxon == "Family unknown")),
                        "Family is unknown for every species: load the Species knowledge sheet (with the Family column filled in), or choose 'Genus' under 'Compare preference at the level of'."))
          t <- t[is.finite(t$D) & t$taxon != "Family unknown", ]
          validate(need(nrow(t) > 0, "No browsing recorded yet, so preference can't be calculated."))
          sh <- any(t$shared)
          if (sh) t <- t[t$shared, ] else {   # nothing in common: the 12 most preferred / avoided per country
            t <- do.call(rbind, lapply(split(t, t$country), function(z) {   # up to 6 most preferred + 6 most avoided
              z <- z[order(-z$D), ]; if (nrow(z) <= 12) z else z[c(1:6, (nrow(z) - 5):nrow(z)), ] })) }
          ord <- tapply(t$D, t$taxon, mean); t$taxon <- factor(t$taxon, levels = names(sort(ord)))
          p <- ggplot(t, aes(x = D, y = taxon, colour = country)) +
            geom_vline(xintercept = 0, colour = "grey40")
          if (sh) p <- p + geom_line(aes(group = taxon), colour = "grey70", linewidth = 1)
          p <- p + geom_point(size = 3.4) +
            scale_colour_manual(values = pal(t$country), name = "Country") +
            scale_x_continuous(limits = c(-1, 1)) +
            labs(x = "Jacobs' selectivity index D", y = NULL,
                 subtitle = if (sh) paste0("Taxa found in both countries (", input$level, ")") else "No taxa in common: up to 6 most preferred and 6 most avoided in each country") +
            theme_dg() + theme(legend.position = "bottom")
          if (input$level != "family") p <- p + theme(axis.text.y = element_text(face = "italic"))
          if (!sh) p <- p + facet_wrap(~country, scales = "free_y")
          p },
        height = { h <- cmp_height(x)
          validate(need(nrow(h) > 0, "No height classes in these data (plant records need a height)."))
          ggplot(h, aes(x = height_class, y = rate, colour = country, group = country)) +
            geom_line(linewidth = 1, position = position_dodge(0.25)) +
            geom_pointrange(aes(ymin = lo, ymax = hi), position = position_dodge(0.25)) +
            scale_colour_manual(values = pal(h$country), name = "Country") +
            scale_y_continuous(labels = pct_axis, limits = c(0, NA)) +
            labs(x = "Height class (cm)", y = paste0("% of ", u, " browsed (95% CI)")) + theme_dg() },
        parts = { pt <- cmp_parts(x)
          validate(need(nrow(pt) > 0, "No plant parts recorded for browsed plants in these data."))
          pt$part <- factor(pt$part, levels = names(sort(tapply(pt$share, pt$part, mean))))
          ggplot(pt, aes(x = part, y = share, fill = country)) +
            geom_col(position = position_dodge(0.8), width = 0.75) +
            coord_flip() +
            scale_fill_manual(values = pal(pt$country), name = "Country") +
            scale_y_continuous(labels = pct_axis, limits = c(0, 1)) +
            labs(x = NULL, y = "Share of browsing records") + theme_dg() })
    })
    output$figui <- renderUI({
      h <- if (input$view == "taxa") { n <- tryCatch(length(unique(cmp_taxa(units(), input$level, data()$know, input$minn)$taxon)), error = function(e) 10)
                                       max(380, 24 * min(n, 30) + 140) } else 420
      plotOutput(session$ns("fig"), height = paste0(h, "px"))
    })

    output$test <- renderPrint({
      x <- units()
      switch(input$view,
        overall = cmp_print("Proportion browsed differs between countries (country effect)", cmp_lrt(cbind(u, nu) ~ 1, cbind(u, nu) ~ country, x)),
        taxa = { y <- x; y$taxon <- cmp_taxon(y$species, input$level, data()$know)
          t <- cmp_taxa(x, input$level, data()$know, input$minn); sh <- unique(t$taxon[t$shared])
          if (length(sh) < 2) return(cat("Fewer than two taxa occur in both countries at this level, so preference can't be compared statistically.\nTry 'Family' (with the Species knowledge sheet loaded) or lower the minimum number of records.\n"))
          y <- y[y$taxon %in% sh, , drop = FALSE]
          cat("Using the", length(sh), "taxa found in both countries.\n")
          cmp_print("Browse rate differs between countries (country effect)", cmp_lrt(cbind(u, nu) ~ taxon, cbind(u, nu) ~ taxon + country, y))
          cmp_print("Countries differ in which taxa are browsed most (taxon x country interaction)", cmp_lrt(cbind(u, nu) ~ taxon + country, cbind(u, nu) ~ taxon * country, y))
          tw <- stats::reshape(t[t$shared, c("country", "taxon", "D")], idvar = "taxon", timevar = "country", direction = "wide")
          if (ncol(tw) == 3 && sum(stats::complete.cases(tw)) >= 5) {
            ct <- suppressWarnings(stats::cor.test(tw[[2]], tw[[3]], method = "spearman", exact = FALSE))
            cat("Spearman correlation of Jacobs' D between countries: rho = ", round(ct$estimate, 2), ", p ", fmt_p(ct$p.value, eq = TRUE), "\n", sep = "")
          } },
        height = { y <- x[!is.na(x$height_class) & x$height_class != "", , drop = FALSE]
          if (length(unique(y$height_class)) < 2) return(cat("Need at least two height classes.\n"))
          cmp_print("Browsing differs between height classes (height class effect)", cmp_lrt(cbind(u, nu) ~ country, cbind(u, nu) ~ country + height_class, y))
          cmp_print("Vertical pattern differs between countries (country x height class interaction)", cmp_lrt(cbind(u, nu) ~ country + height_class, cbind(u, nu) ~ country * height_class, y)) },
        parts = { pt <- cmp_parts(x); ct <- cmp_parts_test(pt)
          m <- if (nrow(pt)) tapply(pt$records, list(pt$part, pt$country), sum) else NULL
          if (is.null(ct)) return(cat("Not enough part categories to test.\n"))
          if (!any(rowSums(m > 0) == ncol(m))) cat("Warning: no part category was recorded in both countries, so the test only shows that different categories were used.\n")
          cat("Chi-square test, country x part eaten", if (ct$mc) "(Monte Carlo p-value, some expected counts < 5)", "\n")
          cat("  X-squared = ", round(ct$stat, 2), if (!ct$mc) paste0(", df = ", ct$df), ", p ", fmt_p(ct$p, eq = TRUE), "\n", sep = "")
          cat("Note: one browsing record can include several parts, so records are counted once per part.\n") })
    })

    words <- reactive(cmp_words(units(), input$basis, input$level, data()$know, input$minn))
    render_words(output, "countries", words)
    register_downloads(output, "countries", tab, fig, 8, 5.5, input = input)
  })
)
