plugin <- list(
  id = "labmorph", title = "Lab & morphology", order = 80,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("Research objective 3: do preferred species differ from other species in nutritional value (lab results) or morphology",
        "(leaf size, shoot length, spines)? Load a Lab results and/or Morphology sheet (templates are in the templates folder),",
        "plus an Availability sheet or Export CSV, which tells the app which species are preferred (Jacobs' index D)."),
      p(class = "help-block", "Lab sheets with two heading rows (e.g. CRUDE PROTEIN % over WHOLE / POWDERED) are read as 'Crude protein % (whole)' and '(powdered)'.",
        "Species may be in a 'Species' or 'Sample name' column; Site and Season columns are optional. A value of 0 is treated as not measured.",
        "Names such as 'Parthenium hysterophorus (dry)' are matched with 'Parthenium hysterophorus' in the preference data."),
      p(class = "help-block", "From NDF, ADF, ADL (lignin) and crude protein the app also calculates cellulose (ADF − ADL), hemicellulose (NDF − ADF),",
        "lignin as % of NDF, the lignin:N ratio (N = crude protein ÷ 6.25 unless a nitrogen column is given) and the protein:NDF ratio."),
      fluidRow(
        column(4, radioButtons(ns("src"), "Traits from", c("Lab results" = "lab", "Morphology sheet" = "morph"), inline = TRUE)),
        column(4, radioButtons(ns("pref"), "Preference from",
                               c("Availability sheet (shoots)" = "avail", "Plant records (Export CSV)" = "plants"))),
        column(4, numericInput(ns("cut"), "Species count as preferred if Jacobs D is above", 0, min = -1, max = 1, step = 0.1))),
      checkboxInput(ns("byseason"), "Compare within each season separately", TRUE),
      plotOutput(ns("fig"), height = "560px"),
      fig_editor(ns),
      words_box(ns),
      h4("Preferred vs other species (Wilcoxon rank-sum test on species means)"),
      tableOutput(ns("tab")),
      h4("Trait and preference (Spearman correlation of species means with Jacobs D)"),
      tableOutput(ns("cor")),
      h4("Species means"),
      tableOutput(ns("means")),
      p(class = "help-block", "Each point is one species (mean of its samples). With few species the tests have little power; report effect sizes and medians as well as p-values."),
      dl_buttons(ns))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    norm_sp <- function(x) tolower(gsub("\\s+", " ", trimws(gsub("\\([^)]*\\)", "", x))))

    traits <- reactive({
      x <- data()[[input$src]]
      validate(need(nrow(x) > 0, if (input$src == "lab")
        "Load a Lab results sheet (see the templates folder) to use this analysis."
        else "Load a Morphology sheet (see the templates folder). Per-plant morphology recorded in the app (Export CSV) is in the Plant traits tab."))
      x$season[is.na(x$season)] <- "Unknown season"
      if (!isTRUE(input$byseason)) x$season <- "All seasons"
      x
    })

    prefs <- reactive({
      d <- data()
      if (input$pref == "avail") {
        a <- d$avail
        validate(need(nrow(a) > 0, "Load an Availability sheet, or choose 'Plant records'."))
        g <- data.frame(season = a$season, species = a$species, av = a$avail, br = a$browsed)
      } else {
        p <- d$plants
        validate(need(nrow(p) > 0, "Load an Export CSV with plant records, or choose 'Availability sheet'."))
        g <- data.frame(season = p$season, species = p$species, av = 1L, br = as.integer(p$used))
      }
      g$season[is.na(g$season)] <- "Unknown season"
      if (!isTRUE(input$byseason)) g$season <- "All seasons"
      g %>% group_by(season, species) %>% summarise(av = sum(av), br = sum(br), .groups = "drop") %>%
        group_by(season) %>%
        mutate(D = jacobs(if (sum(br) > 0) br / sum(br) else NA_real_, av / sum(av))) %>%
        ungroup() %>% mutate(key = norm_sp(species))
    })

    joined <- reactive({
      t <- traits(); pr <- prefs()
      # trait sheet without seasons: compare with preference averaged over seasons
      if (all(t$season %in% c("Unknown season", "All seasons")) && !all(pr$season %in% c("Unknown season", "All seasons"))) {
        pr <- pr %>% group_by(key) %>% summarise(D = mean(D, na.rm = TRUE), .groups = "drop") %>% mutate(season = unique(t$season)[1])
      }
      sm <- t %>% mutate(key = norm_sp(species)) %>%
        group_by(season, species, key, trait) %>% summarise(value = mean(value), samples = n(), .groups = "drop")
      j <- inner_join(sm, select(pr, season, key, D), by = c("season", "key")) %>%
        filter(!is.na(D), !is.nan(D)) %>%
        mutate(group = factor(ifelse(D > input$cut, "Preferred", "Other / avoided"), levels = c("Preferred", "Other / avoided")))
      validate(need(nrow(j) > 0, "No species match between the trait sheet and the preference data. Check that species names (and seasons) are written the same way in both files."))
      j
    })

    tab <- reactive({
      joined() %>% group_by(season, trait) %>%
        summarise(n_preferred = sum(group == "Preferred"), n_other = sum(group != "Preferred"),
                  median_preferred = median(value[group == "Preferred"]), median_other = median(value[group != "Preferred"]),
                  p_value = if (n_preferred >= 3 && n_other >= 3)
                    suppressWarnings(wilcox.test(value[group == "Preferred"], value[group != "Preferred"])$p.value) else NA_real_,
                  .groups = "drop")
    })

    fig <- reactive({
      j <- joined()
      ggplot(j, aes(x = season, y = value, fill = group)) +
        geom_boxplot(outlier.shape = NA, alpha = 0.75, position = position_dodge(0.8), width = 0.7) +
        geom_point(aes(colour = group), position = position_jitterdodge(jitter.width = 0.15, dodge.width = 0.8), size = 2, show.legend = FALSE) +
        facet_wrap(~trait, scales = "free_y") +
        scale_fill_manual(values = c(Preferred = DG_OCHRE, `Other / avoided` = DG_GREEN), name = NULL, drop = FALSE) +
        scale_colour_manual(values = c(Preferred = "#6b4310", `Other / avoided` = "#1b3a22")) +
        labs(x = NULL, y = NULL) + theme_dg() + theme(legend.position = "bottom")
    })
    # output$fig is drawn by register_downloads() (applies the "Edit figure" settings)

    output$tab <- renderTable({
      t <- tab()
      data.frame(Season = t$season, Trait = t$trait, `Preferred species` = t$n_preferred, `Other species` = t$n_other,
                 `Median, preferred` = round(t$median_preferred, 2), `Median, other` = round(t$median_other, 2),
                 `p (Wilcoxon)` = ifelse(is.na(t$p_value), "too few species", fmt_p(t$p_value)), check.names = FALSE)
    })

    output$cor <- renderTable({
      joined() %>% group_by(season, trait) %>%
        summarise(Species = n(),
                  rho = if (n() >= 4) suppressWarnings(cor.test(value, D, method = "spearman")$estimate) else NA_real_,
                  p = if (n() >= 4) suppressWarnings(cor.test(value, D, method = "spearman")$p.value) else NA_real_,
                  .groups = "drop") %>%
        transmute(Season = season, Trait = trait, Species, `Spearman rho` = ifelse(is.na(rho), "–", sprintf("%.2f", rho)),
                  p = ifelse(is.na(p), "too few species", fmt_p(p)))
    })

    output$means <- renderTable({
      joined() %>% mutate(value = round(value, 2)) %>%
        select(Season = season, Species = species, `Jacobs D` = D, Group = group, trait, value) %>%
        mutate(`Jacobs D` = round(`Jacobs D`, 2)) %>%
        pivot_wider(names_from = trait, values_from = value) %>% arrange(Season, desc(`Jacobs D`))
    })


    # ---- Results in words ----
    words <- reactive({
      j <- joined(); tb <- tab()
      cr <- j %>% group_by(season, trait) %>%
        summarise(n = n(), rho = if (n() >= 4) suppressWarnings(cor.test(value, D, method = "spearman")$estimate) else NA_real_,
                  p = if (n() >= 4) suppressWarnings(cor.test(value, D, method = "spearman")$p.value) else NA_real_, .groups = "drop")
      out <- character(0); seasons <- unique(j$season)
      for (se in seasons) {
        js <- j[j$season == se, ]; ts <- tb[tb$season == se, ]; cs <- cr[cr$season == se, ]
        sp <- js %>% distinct(species, group)
        np <- sum(sp$group == "Preferred"); no <- sum(sp$group != "Preferred")
        lead <- if (length(seasons) > 1 && !se %in% c("Unknown season", "All seasons")) paste0("In the ", htmltools::htmlEscape(se), " season, ") else ""
        s <- w_cap(sprintf("%s%d species could be matched between the trait data and the preference data: %d preferred (Jacobs' D > %s) and %d other or avoided species. %d traits were compared.",
                           lead, nrow(sp), np, w_d(input$cut), no, length(unique(js$trait))))
        tested <- ts[!is.na(ts$p_value), ]
        if (!nrow(tested)) s <- paste(s, "The Wilcoxon test needs at least 3 species in each group, so preferred and other species could not be compared statistically.")
        else {
          desc <- function(r, verb) sprintf("%s %s (median %s vs %s; Wilcoxon p %s)", if (r$median_preferred > r$median_other) "higher" else "lower",
                                            htmltools::htmlEscape(r$trait), signif(r$median_preferred, 3), signif(r$median_other, 3), fmt_p(r$p_value, eq = TRUE))
          sg <- tested[tested$p_value < 0.05, ]; tr <- tested[tested$p_value >= 0.05 & tested$p_value < 0.1, ]
          if (nrow(sg)) s <- paste(s, sprintf("Preferred species had %s than other species.", w_and(sapply(seq_len(nrow(sg)), function(i) desc(sg[i, ])))))
          if (nrow(tr)) s <- paste(s, sprintf("They tended to have %s, but %s not significant.", w_and(sapply(seq_len(nrow(tr)), function(i) desc(tr[i, ]))), if (nrow(tr) == 1) "this was" else "these differences were"))
          if (!nrow(sg) && !nrow(tr)) s <- paste(s, sprintf("None of the %d traits tested differed significantly between preferred and other species (Wilcoxon tests, all p ≥ 0.10).", nrow(tested)))
        }
        cs <- cs[!is.na(cs$rho), ]
        if (nrow(cs)) {
          sgc <- cs[cs$p < 0.05, ]
          if (nrow(sgc)) s <- paste(s, sprintf("Across species, Jacobs' D was %s.", w_and(sprintf("%s correlated with %s (Spearman ρ = %s, p %s)",
                                       ifelse(sgc$rho > 0, "positively", "negatively"), htmltools::htmlEscape(sgc$trait), w_d(sgc$rho), fmt_p(sgc$p, eq = TRUE)))))
          else { top <- cs[order(-abs(cs$rho)), ][1:min(2, nrow(cs)), ]
            s <- paste(s, sprintf("No trait was significantly correlated with Jacobs' D; the strongest associations were with %s.",
                                  w_and(sprintf("%s (ρ = %s, p %s)", htmltools::htmlEscape(top$trait), w_d(top$rho), fmt_p(top$p, eq = TRUE))))) }
        }
        out <- c(out, s)
      }
      nsp <- length(unique(j$species))
      out <- c(out, sprintf("<span style='color:#5d6b58'>Note: each species counts once (the mean of its samples), so these tests are based on only %d species and have little power. Several traits were tested, so a single significant result should be interpreted with care.</span>", nsp))
      out
    })
    render_words(output, "objective3_traits", words)
    register_downloads(output, "objective3_traits", tab, fig, 10, 7, input = input)
  })
)
