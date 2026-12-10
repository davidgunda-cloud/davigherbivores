plugin <- list(
  id = "traits", title = "Plant traits", order = 70,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("Morphological traits of browsed and unbrowsed plants (Export CSV, Plant morphology section). Wilcoxon rank-sum test per trait."),
      plotOutput(ns("fig"), height = "520px"),
      fig_editor(ns),
      words_box(ns),
      tableOutput(ns("tab")),
      h4("Spinescence and browsing"),
      tableOutput(ns("spines")),
      dl_buttons(ns))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    TRAITS <- c(height = "Height (cm)", canopy = "Canopy diameter (cm)", stemDiam = "Stem diameter (cm)", stems = "Number of stems",
                spineLength = "Spine length (mm)", leafLength = "Leaf length (mm)", leafWidth = "Leaf width (mm)", leafArea = "Leaf area (cm²)")
    long <- reactive({
      x <- data()$plants
      validate(need(nrow(x) > 0, "Load an Export CSV from the app with plant records to use this analysis."))
      keep <- intersect(names(TRAITS), names(x))
      out <- x %>% select(species, used, all_of(keep)) %>%
        pivot_longer(all_of(keep), names_to = "trait", values_to = "value") %>%
        filter(!is.na(value)) %>%
        mutate(trait = factor(TRAITS[trait], levels = TRAITS), browsed = ifelse(used, "Browsed", "Not browsed"))
      validate(need(nrow(out) > 0, "No trait measurements in these records yet."))
      out
    })
    tab <- reactive({
      long() %>% group_by(trait) %>%
        summarise(n_browsed = sum(browsed == "Browsed"), n_not = sum(browsed == "Not browsed"),
                  median_browsed = median(value[browsed == "Browsed"]), median_not = median(value[browsed == "Not browsed"]),
                  p_value = if (n_browsed >= 3 && n_not >= 3) suppressWarnings(wilcox.test(value[browsed == "Browsed"], value[browsed == "Not browsed"])$p.value) else NA_real_,
                  .groups = "drop")
    })
    fig <- reactive({
      ggplot(long(), aes(x = browsed, y = value, fill = browsed)) +
        geom_boxplot(outlier.shape = NA, alpha = 0.8) + geom_jitter(width = 0.15, size = 1, alpha = 0.5) +
        facet_wrap(~trait, scales = "free_y") +
        scale_fill_manual(values = c(Browsed = DG_OCHRE, `Not browsed` = DG_GREEN), guide = "none") +
        labs(x = NULL, y = NULL) + theme_dg()
    })
    # output$fig is drawn by register_downloads() (applies the "Edit figure" settings)
    output$tab <- renderTable({
      t <- tab()
      data.frame(Trait = as.character(t$trait), `n browsed` = t$n_browsed, `n not browsed` = t$n_not,
                 `Median, browsed` = round(t$median_browsed, 1), `Median, not browsed` = round(t$median_not, 1),
                 `p (Wilcoxon)` = ifelse(is.na(t$p_value), "–", format.pval(t$p_value, digits = 2)), check.names = FALSE)
    })
    output$spines <- renderTable({
      x <- data()$plants
      x <- x[!is.na(x$spines) & x$spines != "", , drop = FALSE]
      validate(need(nrow(x) > 0, "No spinescence recorded."))
      x %>% group_by(Spinescence = spines) %>%
        summarise(Plants = n(), Browsed = sum(used), .groups = "drop") %>% mutate(`% browsed` = pct_lab(Browsed / Plants))
    })
    # ---- Results in words ----
    words <- reactive({
      t <- tab(); l <- long(); out <- character(0)
      nb <- length(unique(paste(l$species, l$browsed)))
      tested <- t[!is.na(t$p_value), ]
      s <- sprintf("%d plant traits were compared between browsed and unbrowsed plants.", nrow(t))
      if (!nrow(tested)) s <- paste(s, "The Wilcoxon test needs at least 3 plants in each group, so no trait could be tested yet.")
      else {
        desc <- function(r) sprintf("%s %s (median %s vs %s; Wilcoxon p %s)", if (r$median_browsed > r$median_not) "higher" else "lower",
                                    tolower(as.character(r$trait)), signif(r$median_browsed, 3), signif(r$median_not, 3), fmt_p(r$p_value, eq = TRUE))
        sg <- tested[tested$p_value < 0.05, ]; tr <- tested[tested$p_value >= 0.05 & tested$p_value < 0.1, ]
        if (nrow(sg)) s <- paste(s, sprintf("Browsed plants had %s than unbrowsed plants.", w_and(sapply(seq_len(nrow(sg)), function(i) desc(sg[i, ])))))
        if (nrow(tr)) s <- paste(s, sprintf("They tended to have %s, but %s not significant.", w_and(sapply(seq_len(nrow(tr)), function(i) desc(tr[i, ]))), if (nrow(tr) == 1) "this was" else "these differences were"))
        if (!nrow(sg) && !nrow(tr)) s <- paste(s, sprintf("None of the %d traits tested differed significantly between browsed and unbrowsed plants (Wilcoxon tests, all p ≥ 0.10).", nrow(tested)))
      }
      out <- c(out, s)
      x <- data()$plants; x <- x[!is.na(x$spines) & x$spines != "", , drop = FALSE]
      if (nrow(x)) { sp <- x %>% group_by(spines) %>% summarise(n = n(), b = sum(used), .groups = "drop") %>% mutate(r = b / n) %>% arrange(desc(r))
        out <- c(out, sprintf("By spinescence, the share of plants browsed was %s.", w_and(sprintf("%s for %s (%d plants)", pct_lab(sp$r), htmltools::htmlEscape(tolower(sp$spines)), sp$n)))) }
      out <- c(out, "<span style='color:#5d6b58'>Note: plants of different species are pooled here; differences between browsed and unbrowsed plants may partly reflect which species were browsed.</span>")
      out
    })
    render_words(output, "plant_traits", words)
    register_downloads(output, "plant_traits", tab, fig, 10, 7, input = input)
  })
)
