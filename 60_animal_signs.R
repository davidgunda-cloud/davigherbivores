plugin <- list(
  id = "signs", title = "Animal signs", order = 60,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("Animal signs from the Export CSV: total count per animal and site, and how many plots each animal was found in."),
      plotOutput(ns("fig"), height = "420px"),
      fig_editor(ns),
      words_box(ns),
      tableOutput(ns("tab")),
      h4("Dung freshness"),
      tableOutput(ns("fresh")),
      dl_buttons(ns))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    sg <- reactive({
      x <- data()$signs
      validate(need(nrow(x) > 0, "Load an Export CSV from the app with animal sign records to use this analysis."))
      x
    })
    tab <- reactive({
      x <- sg()
      plots <- x %>% group_by(site) %>% summarise(site_plots = n_distinct(plot), .groups = "drop")
      x %>% group_by(site, animal) %>%
        summarise(signs = sum(count), records = n(), plots_with_signs = n_distinct(plot), .groups = "drop") %>%
        left_join(plots, by = "site") %>%
        mutate(plot_occupancy = plots_with_signs / site_plots) %>% arrange(site, desc(signs))
    })
    fig <- reactive({
      ggplot(tab(), aes(x = reorder(animal, signs), y = signs, fill = site)) +
        geom_col(position = "dodge") + coord_flip() +
        scale_fill_manual(values = c(DG_GREEN, DG_OCHRE, "#7c3aed", "#5d6b58", "#0f766e")) +
        labs(x = NULL, y = "Signs counted", fill = "Site") + theme_dg() + theme(legend.position = "bottom")
    })
    # output$fig is drawn by register_downloads() (applies the "Edit figure" settings)
    output$tab <- renderTable({
      t <- tab()
      data.frame(Site = t$site, Animal = t$animal, `Signs counted` = t$signs, Records = t$records,
                 `Plots with signs` = paste0(t$plots_with_signs, " of ", t$site_plots),
                 `Plot occupancy` = pct_lab(t$plot_occupancy), check.names = FALSE)
    })
    output$fresh <- renderTable({
      x <- sg() %>% filter(signType == "dung", !is.na(freshness))
      validate(need(nrow(x) > 0, "No dung records with freshness."))
      as.data.frame.matrix(table(Animal = x$animal, Freshness = x$freshness)) %>% tibble::rownames_to_column("Animal")
    })
    # ---- Results in words ----
    words <- reactive({
      t <- tab(); x <- sg(); out <- character(0)
      for (st in unique(t$site)) {
        z <- t[t$site == st, ] %>% arrange(desc(signs))
        s <- sprintf("At %s, %s signs of %d animal %s were counted in %d plots.", htmltools::htmlEscape(st), w_num(sum(z$signs)), nrow(z),
                     if (nrow(z) == 1) "type" else "types", z$site_plots[1])
        k <- min(3, nrow(z))
        s <- paste(s, sprintf("The most frequent %s %s.", if (k == 1) "was" else "were",
                              w_and(sprintf("%s (%s signs, found in %d of %d plots, %s)", htmltools::htmlEscape(z$animal[1:k]), w_num(z$signs[1:k]),
                                            z$plots_with_signs[1:k], z$site_plots[1:k], pct_lab(z$plot_occupancy[1:k])))))
        if (nrow(z) > k) s <- paste(s, sprintf("Signs of %s were also recorded.", w_and(htmltools::htmlEscape(z$animal[(k + 1):nrow(z)]))))
        out <- c(out, s)
      }
      d <- x %>% filter(signType == "dung", !is.na(freshness))
      if (nrow(d)) { f <- sort(table(d$freshness), decreasing = TRUE)
        out <- c(out, sprintf("Of %d dung records with freshness noted, %s.", nrow(d), w_and(sprintf("%s were %s", pct_lab(as.numeric(f) / nrow(d)), tolower(names(f)))))) }
      out
    })
    render_words(output, "animal_signs", words)
    register_downloads(output, "animal_signs", tab, fig, 8, 5, input = input)
  })
)
