plugin <- list(
  id = "sites", title = "Sites and seasons", order = 40,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("Browsing compared between sites and seasons. Set the Site and Season filters on the left to “All” to compare everything."),
      radioButtons(ns("src"), "Based on",
                   c("Shoots in the Availability sheet" = "avail", "Plants in the Export CSV" = "plants"), inline = TRUE),
      plotOutput(ns("fig"), height = "420px"),
      fig_editor(ns),
      words_box(ns),
      tableOutput(ns("tab")),
      h4("Model"),
      verbatimTextOutput(ns("model")),
      dl_buttons(ns))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    base <- reactive({
      d <- data()
      if (input$src == "avail") {
        x <- d$avail
        validate(need(nrow(x) > 0, "Load an Availability sheet, or choose 'Plants'."))
        data.frame(site = x$site, season = x$season, plot = x$plot, n = x$avail, k = x$browsed)
      } else {
        x <- d$plants
        validate(need(nrow(x) > 0, "Load an Export CSV with plant records, or choose 'Shoots'."))
        data.frame(site = x$site, season = x$season, plot = x$plot, n = 1L, k = as.integer(x$used))
      }
    })
    tab <- reactive({
      base() %>% group_by(site, season) %>%
        summarise(plots = n_distinct(plot), total = sum(n), browsed = sum(k), .groups = "drop") %>%
        mutate(prop = browsed / total, lo = ci_lo(browsed, total), hi = ci_hi(browsed, total))
    })
    fig <- reactive({
      ggplot(tab(), aes(x = site, y = prop, fill = season)) +
        geom_col(position = position_dodge(0.8), width = 0.7) +
        geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(0.8), width = 0.2) +
        scale_y_continuous(labels = pct_axis, limits = c(0, 1)) +
        scale_fill_manual(values = c(DG_GREEN, DG_OCHRE, "#7c3aed", "#5d6b58", "#0f766e", "#be185d", "#a16207")) +
        labs(x = NULL, y = if (input$src == "avail") "Shoots browsed" else "Plants browsed", fill = "Season") +
        theme_dg() + theme(axis.text.x = element_text(angle = 15, hjust = 1))
    })
    # output$fig is drawn by register_downloads() (applies the "Edit figure" settings)
    output$tab <- renderTable({
      t <- tab()
      data.frame(Site = t$site, Season = t$season, Plots = t$plots,
                 Total = t$total, Browsed = t$browsed, `% browsed` = pct_lab(t$prop),
                 `95% CI` = paste0(pct_lab(t$lo), " – ", pct_lab(t$hi)), check.names = FALSE)
    })
    output$model <- renderPrint({
      x <- base(); x$not <- pmax(x$n - x$k, 0)
      terms <- c(if (length(unique(x$site)) > 1) "site", if (length(unique(x$season)) > 1) "season")
      if (!length(terms)) return(cat("Only one site and one season in the selection; nothing to compare."))
      if (sum(x$k) == 0) return(cat("No browsing recorded yet, so no model."))
      f <- as.formula(paste("cbind(k, not) ~", paste(terms, collapse = " + ")))
      cat("Binomial GLM:", deparse(f), "\n\n")
      m <- glm(f, family = quasibinomial, data = x)
      print(summary(m)); print(anova(m, test = "F"))
    })
    # ---- Results in words ----
    words <- reactive({
      t <- tab(); x <- base(); x$not <- pmax(x$n - x$k, 0); out <- character(0)
      if (!nrow(t)) return(out)
      unit <- if (input$src == "avail") "shoots" else "plants"
      lab <- function(i) htmltools::htmlEscape(paste0(t$site[i], ", ", t$season[i]))
      s <- sprintf("In total, %s of %s %s were browsed (%s).", w_num(sum(t$browsed)), w_num(sum(t$total)), unit, pct_lab(sum(t$browsed) / sum(t$total)))
      if (nrow(t) >= 2) { hi <- which.max(t$prop); lo <- which.min(t$prop)
        s <- paste(s, sprintf("Browsing was highest in %s (%s) and lowest in %s (%s).", lab(hi), pct_lab(t$prop[hi]), lab(lo), pct_lab(t$prop[lo]))) }
      terms <- c(if (length(unique(x$site)) > 1) "site", if (length(unique(x$season)) > 1) "season")
      if (length(terms) && sum(x$k) > 0) {
        a <- tryCatch({ m <- glm(as.formula(paste("cbind(k, not) ~", paste(terms, collapse = " + "))), family = quasibinomial, data = x); list(a = anova(m, test = "F"), df2 = m$df.residual) }, error = function(e) NULL)
        if (!is.null(a)) for (tm in terms) {
          r <- a$a[tm, ]; pv <- r[["Pr(>F)"]]
          rates <- x %>% group_by(g = .data[[tm]]) %>% summarise(r = sum(k) / sum(n), .groups = "drop") %>% arrange(desc(r))
          rl <- w_and(paste0(htmltools::htmlEscape(rates$g), " (", pct_lab(rates$r), ")"))
          noun <- if (tm == "site") "sites" else "seasons"
          s <- paste(s, sprintf("The proportion of %s browsed %s between %s: %s (quasi-binomial GLM, F(%d, %d) = %.2f, p %s).", unit,
                                if (pv < 0.05) "differed significantly" else if (pv < 0.1) "tended to differ (not significant)" else "did not differ significantly",
                                noun, rl, as.integer(r$Df), as.integer(a$df2), r$F, fmt_p(pv, eq = TRUE)))
        }
      } else if (!length(terms)) s <- paste(s, "Only one site and one season are in the selection, so there is nothing to compare; set the filters on the left to All.")
      c(out, s)
    })
    render_words(output, "sites_seasons", words)
    register_downloads(output, "sites_seasons", tab, fig, 8, 5, input = input)
  })
)
