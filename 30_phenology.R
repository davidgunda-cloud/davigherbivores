plugin <- list(
  id = "phenology", title = "Phenology", order = 30,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("Phenology sheet. Share of observations answered “Yes” for each phenophase, per species, and the green leaf cover classes."),
      plotOutput(ns("fig"), height = "460px"),
      fig_editor(ns),
      words_box(ns),
      h4("Green leaf cover on the crown"),
      plotOutput(ns("cover"), height = "360px"),
      h4("Phenology and browsing"),
      p("Needs an Availability sheet for the same sites and seasons. Each point is one species at one site in one season."),
      plotOutput(ns("link"), height = "380px"),
      verbatimTextOutput(ns("linktest")),
      dl_buttons(ns))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    ph <- reactive({
      x <- data()$phen
      validate(need(nrow(x) > 0, "Load a Phenology sheet (from the app, or your own Excel in the same layout) to use this analysis."))
      x
    })
    phases <- reactive(sub("^ph__", "", grep("^ph__", names(ph()), value = TRUE)))
    tab <- reactive({
      ph() %>%
        pivot_longer(starts_with("ph__"), names_to = "phase", values_to = "answer") %>%
        mutate(phase = factor(sub("^ph__", "", phase), levels = phases())) %>%
        filter(!is.na(answer)) %>%
        group_by(species, phase) %>%
        summarise(observations = n(), yes = sum(answer == "yes"), not_sure = sum(answer == "unsure"), .groups = "drop") %>%
        mutate(share_yes = yes / observations)
    })
    fig <- reactive({
      t <- tab()
      validate(need(nrow(t) > 0, "No answers in these phenology records."))
      ggplot(t, aes(x = phase, y = species, fill = share_yes)) +
        geom_tile(colour = "white") +
        geom_text(aes(label = pct_lab(share_yes)), size = 3.1) +
        scale_fill_gradient(low = DG_LIGHT, high = DG_GREEN, limits = c(0, 1), labels = pct_axis, name = "Yes") +
        labs(x = NULL, y = NULL) + theme_dg() +
        theme(axis.text.x = element_text(angle = 35, hjust = 1), axis.text.y = element_text(face = "italic"), panel.grid = element_blank())
    })
    # output$fig is drawn by register_downloads() (applies the "Edit figure" settings)
    output$cover <- renderPlot({
      x <- ph() %>% filter(!is.na(cover)) %>% mutate(cover = factor(cover, levels = COVER_LEVELS))
      validate(need(nrow(x) > 0, "No green cover classes recorded."))
      ggplot(x, aes(x = species, fill = cover)) +
        geom_bar(position = "fill", show.legend = TRUE) + coord_flip() +
        scale_fill_manual(values = colorRampPalette(c("#d9c9a3", DG_GREEN))(length(COVER_LEVELS)), drop = FALSE, name = "Green cover") +
        scale_y_continuous(labels = pct_axis) +
        labs(x = NULL, y = "Share of observations") + theme_dg() + theme(axis.text.y = element_text(face = "italic"))
    })
    link <- reactive({
      a <- data()$avail
      if (!nrow(a)) return(data.frame())
      pa <- a %>% group_by(site, season, species) %>%
        summarise(available = sum(avail), browsed = sum(browsed), .groups = "drop") %>% mutate(prop = browsed / available)
      pc <- ph() %>% group_by(site, season, species) %>%
        summarise(green_cover = mean(cover_mid, na.rm = TRUE), .groups = "drop") %>% filter(!is.nan(green_cover))
      inner_join(pa, pc, by = c("site", "season", "species"))
    })
    output$link <- renderPlot({
      l <- link()
      validate(need(nrow(l) > 0, "Load an Availability sheet with matching site, season and species names to see this."))
      ggplot(l, aes(x = green_cover, y = prop)) +
        geom_point(aes(size = available), colour = DG_OCHRE, alpha = 0.8) +
        (if (requireNamespace("ggrepel", quietly = TRUE))
           ggrepel::geom_text_repel(aes(label = species), size = 3.2, fontface = "italic", box.padding = 0.4, min.segment.length = 0.2, seed = 1, max.overlaps = Inf)
         else geom_text(aes(label = species), vjust = -1, size = 3.2, fontface = "italic")) +
        scale_y_continuous(labels = pct_axis, limits = c(0, 1)) + scale_x_continuous(limits = c(0, 100)) +
        labs(x = "Green leaf cover (% of crown, class midpoint)", y = "Shoots browsed", size = "Shoots available") + theme_dg()
    })
    output$linktest <- renderPrint({
      l <- link()
      if (nrow(l)) l <- l[is.finite(l$green_cover) & is.finite(l$prop), , drop = FALSE]
      if (nrow(l) < 5) return(cat("A correlation test needs at least 5 species × site × season combinations."))
      if (length(unique(l$green_cover)) < 2 || length(unique(l$prop)) < 2) return(cat("Green cover or browsing does not vary across these combinations, so no correlation can be tested."))
      print(suppressWarnings(cor.test(l$green_cover, l$prop, method = "spearman")))
    })
    # ---- Results in words ----
    words <- reactive({
      x <- ph(); t <- tab(); out <- character(0)
      if (!nrow(t)) return(out)
      ov <- t %>% group_by(phase) %>% summarise(obs = sum(observations), yes = sum(yes), .groups = "drop") %>%
        mutate(share = yes / obs) %>% arrange(desc(share))
      s <- sprintf("Phenology was recorded for %d species (%s observations).", length(unique(x$species)), w_num(nrow(x)))
      top <- ov[ov$share > 0, ][1:min(3, sum(ov$share > 0)), ]
      if (nrow(top) && !is.na(top$phase[1])) s <- paste(s, sprintf("The phenophases seen most often were %s.",
                                       w_and(sprintf("%s (%s of observations)", tolower(as.character(top$phase)), pct_lab(top$share)))))
      none <- ov$phase[ov$share == 0]
      if (length(none)) s <- paste(s, sprintf("%s %s not observed at all.", w_cap(w_and(tolower(as.character(none)))), if (length(none) == 1) "was" else "were"))
      out <- c(out, s)
      # species highlights for flowering and fruiting
      hl <- function(pat, what) {
        z <- t[grepl(pat, t$phase, ignore.case = TRUE), ] %>% group_by(species) %>% summarise(sh = max(share_yes), .groups = "drop") %>% filter(sh >= 0.5) %>% arrange(desc(sh))
        if (nrow(z)) sprintf("%s in at least half of the observations: %s.", what, w_and(paste0(w_sp(z$species), " (", pct_lab(z$sh), ")"))) else ""
      }
      s2 <- trimws(paste(hl("flower", "Species with flowers or flower buds"), hl("fruit", "Species with fruits")))
      if (nzchar(s2)) out <- c(out, s2)
      cv <- x %>% filter(!is.na(cover_mid)) %>% group_by(species) %>% summarise(m = mean(cover_mid), n = n(), .groups = "drop") %>% arrange(m)
      if (nrow(cv)) {
        allm <- mean(x$cover_mid, na.rm = TRUE)
        s3 <- sprintf("Average green leaf cover on the crown was about %d%% (class midpoints).", round(allm))
        if (nrow(cv) >= 2) s3 <- paste(s3, sprintf("It was lowest in %s (about %d%%) and highest in %s (about %d%%).",
                                                   w_sp(cv$species[1]), round(cv$m[1]), w_sp(cv$species[nrow(cv)]), round(cv$m[nrow(cv)])))
        out <- c(out, s3)
      }
      l <- link(); if (nrow(l)) l <- l[is.finite(l$green_cover) & is.finite(l$prop), , drop = FALSE]
      ct <- if (nrow(l) >= 5 && length(unique(l$green_cover)) > 1 && length(unique(l$prop)) > 1)
        tryCatch(suppressWarnings(cor.test(l$green_cover, l$prop, method = "spearman")), error = function(e) NULL) else NULL
      if (nrow(l) >= 5 && is.null(ct))
        out <- c(out, sprintf("Browsing and green cover could not be correlated: across the %d matching species \u00d7 site \u00d7 season combinations, one of them does not vary.", nrow(l)))
      if (!is.null(ct) && is.finite(ct$p.value)) {
        rho <- unname(ct$estimate); pv <- ct$p.value
        out <- c(out, if (pv < 0.05) sprintf("Across %d species × site × season combinations, browsing was significantly %s where green cover was higher (Spearman ρ = %s, p %s).",
                                             nrow(l), if (rho > 0) "higher" else "lower", w_d(rho), fmt_p(pv, eq = TRUE))
                      else sprintf("Across %d species × site × season combinations, browsing was not significantly related to green cover (Spearman ρ = %s, p %s).", nrow(l), w_d(rho), fmt_p(pv, eq = TRUE)))
      }
      out
    })
    render_words(output, "phenology", words)
    register_downloads(output, "phenology", tab, fig, 9, 6, input = input)
  })
)
