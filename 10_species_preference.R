plugin <- list(
  id = "preference", title = "Species preference", order = 10,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("Browse rate per species, and Jacobs' selectivity index D:",
        tags$b("+1"), "strongly preferred,", tags$b("0"), "used in proportion to availability,", tags$b("−1"), "avoided."),
      fluidRow(
        column(6, radioButtons(ns("basis"), "Data used",
                               c("Availability sheet (shoots available / browsed)" = "avail",
                                 "Plant records: count plants" = "plants",
                                 "Plant records: count shoots" = "shoots"))),
        column(3, selectInput(ns("split"), "Calculate Jacobs' D separately for each",
                              c("No split (all data together)" = "none", "Habitat" = "habitat", "Season" = "season", "Site" = "site"))),
        column(3, numericInput(ns("minn"), "Only species recorded at least this many times (plants or sheet rows)", 3, min = 1, step = 1))),
      uiOutput(ns("figui")),
      fig_editor(ns),
      words_box(ns),
      tableOutput(ns("tab")),
      h4("Statistical test"),
      verbatimTextOutput(ns("test")),
      dl_buttons(ns))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    # pick a data source that is actually loaded
    observe({
      d <- data()
      if (!nrow(d$avail) && nrow(d$plants) && isolate(input$basis) == "avail") updateRadioButtons(session, "basis", selected = "plants")
      if (nrow(d$avail) && !nrow(d$plants) && isolate(input$basis) != "avail") updateRadioButtons(session, "basis", selected = "avail")
    })
    # one common table: species, a (available units), u (used units), rec (records), rec_used (records with browsing)
    base <- reactive({
      d <- data()
      if (input$basis == "avail") {
        x <- d$avail
        validate(need(nrow(x) > 0, "Load an Availability sheet (or utilization table) to use this option, or choose Plant records."))
        out <- data.frame(species = x$species, a = x$avail, u = x$browsed, rec = 1L, rec_used = as.integer(x$browsed > 0))
      } else {
        x <- d$plants
        validate(need(nrow(x) > 0, "Load an Export CSV from the app (with plant records), or choose 'Availability sheet'."))
        if (input$basis == "shoots") {
          x <- x[!is.na(x$shootsTotal), , drop = FALSE]
          validate(need(nrow(x) > 0, "These records have no shoot counts. Choose 'count plants'."))
          out <- data.frame(species = x$species, a = x$shootsTotal, u = ifelse(x$used, coalesce(x$shootsBrowsed, 0L), 0L),
                            rec = 1L, rec_used = as.integer(x$used))
        } else {
          out <- data.frame(species = x$species, a = 1L, u = as.integer(x$used), rec = 1L, rec_used = as.integer(x$used))
        }
      }
      # plot ID made unique within site and habitat, so "Plot 1" in two habitats counts as two plots
      pl <- if ("plot" %in% names(x)) txt(x$plot) else rep(NA_character_, nrow(x))
      st <- if ("site" %in% names(x)) txt(x$site) else ""; hb <- if ("habitat" %in% names(x)) txt(x$habitat) else ""
      out$plot <- ifelse(is.na(pl), NA_character_, paste(st, hb, pl, sep = " | "))
      sp <- input$split
      if (sp == "none" || !(sp %in% names(x))) {
        out$group <- "All data"
      } else {
        g <- as.character(x[[sp]])
        g[is.na(g) | trimws(g) == ""] <- paste(tools::toTitleCase(sp), "not given")
        out$group <- g
      }
      out
    })
    tab <- reactive({
      base() %>% group_by(group, species) %>%
        summarise(records = sum(rec), records_used = sum(rec_used), available = sum(a), used = sum(u), .groups = "drop") %>%
        group_by(group) %>%
        mutate(browse_rate = ifelse(available > 0, used / available, NA_real_),
               p_avail = available / sum(available),
               r_use = if (sum(used) > 0) used / sum(used) else NA_real_,
               D = jacobs(r_use, p_avail)) %>%
        ungroup() %>%
        filter(records >= input$minn) %>%
        arrange(group, desc(D))
    })
    fig <- reactive({
      t <- tab() %>% filter(!is.na(D))
      validate(need(nrow(t) > 0, "No browsing recorded yet, so preference can't be calculated."))
      ord <- t %>% group_by(species) %>% summarise(m = mean(D)) %>% arrange(m)   # same species order in every panel
      t$species <- factor(t$species, levels = ord$species)
      p <- ggplot(t, aes(x = species, y = D, fill = D > 0)) +
        geom_col() + geom_hline(yintercept = 0) +
        coord_flip(ylim = c(-1, 1)) +
        scale_fill_manual(values = c(`TRUE` = DG_GREEN, `FALSE` = DG_OCHRE), guide = "none") +
        labs(x = NULL, y = "Jacobs' selectivity index D") +
        theme_dg() + theme(axis.text.y = element_text(face = "italic"))
      if (length(unique(t$group)) > 1) p <- p + facet_wrap(~group, nrow = 1)
      p
    })
    output$figui <- renderUI({
      n_sp <- length(unique(tab()$species))
      plotOutput(session$ns("fig"), height = paste0(max(380, 26 * n_sp + 120), "px"))
    })
    # output$fig is drawn by register_downloads() (applies the "Edit figure" settings)
    output$tab <- renderTable({
      t <- tab()
      unit <- if (input$basis == "plants") "plants" else "shoots"
      rec <- if (input$basis == "avail") "Sheet rows" else "Plants"
      out <- data.frame(Group = t$group, Species = t$species, Records = t$records, `Records with browsing` = t$records_used,
                 Available = t$available, Used = t$used, `Browse rate` = pct_lab(t$browse_rate),
                 `Share available` = pct_lab(t$p_avail), `Share of use` = pct_lab(t$r_use),
                 `Jacobs D` = round(t$D, 2), check.names = FALSE)
      names(out)[1] <- if (input$split == "none") "Data" else tools::toTitleCase(input$split)
      names(out)[3:6] <- c(rec, paste(rec, "with browsing"), paste(unit, "available"), paste(unit, "browsed"))
      out
    })
    # likelihood-ratio test between two nested binomial models; mixed model with (1 | plot) when plot IDs exist
    lrt <- function(f0, f1, d, mixed) {
      r <- tryCatch({
        if (mixed) {
          m0 <- suppressWarnings(suppressMessages(lme4::glmer(update(f0, . ~ . + (1 | plot)), family = binomial, data = d,
                                                              control = lme4::glmerControl(optimizer = "bobyqa"))))
          m1 <- suppressWarnings(suppressMessages(lme4::glmer(update(f1, . ~ . + (1 | plot)), family = binomial, data = d,
                                                              control = lme4::glmerControl(optimizer = "bobyqa"))))
          a <- suppressWarnings(anova(m0, m1))
          list(chisq = a$Chisq[2], df = a$Df[2], p = a[["Pr(>Chisq)"]][2], singular = lme4::isSingular(m1))
        } else {
          m0 <- glm(f0, family = binomial, data = d); m1 <- glm(f1, family = binomial, data = d)
          a <- anova(m0, m1, test = "Chisq")
          disp <- sum(residuals(m1, type = "pearson")^2) / m1$df.residual
          # quasi-binomial F-test: same model, but the variance is scaled by the estimated overdispersion
          q0 <- glm(f0, family = quasibinomial, data = d); q1 <- glm(f1, family = quasibinomial, data = d)
          qa <- anova(q0, q1, test = "F")
          list(chisq = a$Deviance[2], df = a$Df[2], p = a[["Pr(>Chi)"]][2], disp = disp,
               qF = qa$F[2], qdf2 = q1$df.residual, qp = qa[["Pr(>F)"]][2])
        }
      }, error = function(e) list(error = conditionMessage(e)))
      r
    }
    show_lrt <- function(label, r) {
      if (!is.null(r$error)) return(cat(label, ": model could not be fitted (", r$error, ")\n", sep = ""))
      cat(label, ": LR chi-square = ", round(r$chisq, 2), ", df = ", r$df, ", p ", fmt_p(r$p, eq = TRUE), "\n", sep = "")
      if (isTRUE(r$singular)) cat("  (plot random effect is close to zero - singular fit; result is similar to a model without plot)\n")
      if (!is.null(r$disp) && is.finite(r$disp)) {
        if (r$disp > 1.2) cat("  overdispersion ", round(r$disp, 1), "x: rows are probably not independent, so the p-value above may be too small\n", sep = "")
        if (!is.null(r$qF) && is.finite(r$qF))
          cat("  corrected for overdispersion (quasi-binomial F-test): F(", r$df, ", ", r$qdf2, ") = ", round(r$qF, 2),
              ", p ", fmt_p(r$qp, eq = TRUE), if (r$disp > 1.2) "  <- report this one" else "", "\n", sep = "")
      }
    }
    prep <- function(x) {
      x$nu <- pmax(x$a - x$u, 0)
      n_plot <- length(unique(na.omit(x$plot)))
      mixed <- requireNamespace("lme4", quietly = TRUE) && n_plot >= 5
      if (mixed) x <- x[!is.na(x$plot), , drop = FALSE]
      list(x = x, mixed = mixed, n_plot = n_plot)
    }
    one_test <- function(x) {
      agg <- x %>% group_by(species) %>% summarise(u = sum(u), n = sum(a) - sum(u), .groups = "drop")
      if (nrow(agg) < 2) return(cat("Need at least two species.\n"))
      m <- as.matrix(agg[, c("u", "n")]); rownames(m) <- agg$species; colnames(m) <- c("browsed", "not browsed")
      if (any(colSums(m) == 0)) return(cat("All units have the same browsing status, so no test is possible.\n"))
      ct <- suppressWarnings(chisq.test(m))
      mc <- any(ct$expected < 5)
      if (mc) ct <- chisq.test(m, simulate.p.value = TRUE, B = 5000)
      cat("Chi-square test, species x browsed/not browsed (totals pooled)", if (mc) "- Monte Carlo p-value, some expected counts < 5", "\n")
      cat("  X-squared = ", round(ct$statistic, 2), if (!mc) paste0(", df = ", ct$parameter), ", p ", fmt_p(ct$p.value, eq = TRUE), "\n", sep = "")
      pr <- prep(x)
      lab <- if (pr$mixed) paste0("Binomial GLMM, species effect, random intercept for plot (", pr$n_plot, " plots)")
             else "Binomial GLM, species effect (no plot IDs, so rows are treated as independent)"
      show_lrt(lab, lrt(cbind(u, nu) ~ 1, cbind(u, nu) ~ species, pr$x, pr$mixed))
      if (any(agg$u == 0)) cat("  (species never browsed, D = -1, make single-species estimates unstable; the overall test is still valid)\n")
    }
    output$test <- renderPrint({
      t <- tab()
      x <- base()
      x <- x[paste(x$group, x$species) %in% paste(t$group, t$species) & x$a > 0, , drop = FALSE]
      groups <- unique(x$group)
      for (gr in groups) {
        if (length(groups) > 1) cat("==== ", gr, " ====\n", sep = "")
        one_test(x[x$group == gr, , drop = FALSE])
        cat("\n")
      }
      if (length(groups) > 1) {
        shared <- x %>% group_by(species) %>% summarise(k = n_distinct(group)) %>% filter(k == length(groups)) %>% pull(species)
        y <- x[x$species %in% shared, , drop = FALSE]
        if (length(shared) >= 2) {
          pr <- prep(y)
          cat("==== Comparing groups (", length(shared), " species found in every group) ====\n", sep = "")
          cat(if (pr$mixed) paste0("Binomial GLMM with random intercept for plot (", pr$n_plot, " plots).\n")
              else "Binomial GLM (no plot IDs, so rows are treated as independent; add a 'plot' column for a mixed model).\n")
          show_lrt("Overall browse rate differs between groups (group effect)",
                   lrt(cbind(u, nu) ~ species, cbind(u, nu) ~ species + group, pr$x, pr$mixed))
          show_lrt("Species preference differs between groups (species x group interaction)",
                   lrt(cbind(u, nu) ~ species + group, cbind(u, nu) ~ species * group, pr$x, pr$mixed))
          cat("A small p for the interaction means the ranking of species is not the same in every group.\n")
        } else cat("Fewer than two species occur in every group, so groups can't be compared statistically.\n")
      }
    })

    # ---- Results in words ----
    stat_txt <- function(r, mixed) {
      if (is.null(r) || !is.null(r$error) || is.null(r$p) || is.na(r$p)) return(NULL)
      if (mixed) return(list(p = r$p, txt = sprintf("binomial GLMM with plot as random effect, LR χ² = %.2f, df = %d, p %s", r$chisq, as.integer(r$df), fmt_p(r$p, eq = TRUE))))
      if (!is.null(r$disp) && is.finite(r$disp) && r$disp > 1.2 && !is.null(r$qF) && is.finite(r$qF))
        return(list(p = r$qp, txt = sprintf("quasi-binomial GLM, F(%d, %d) = %.2f, p %s", as.integer(r$df), as.integer(r$qdf2), r$qF, fmt_p(r$qp, eq = TRUE))))
      list(p = r$p, txt = sprintf("binomial GLM, LR χ² = %.2f, df = %d, p %s", r$chisq, as.integer(r$df), fmt_p(r$p, eq = TRUE)))
    }
    words <- reactive({
      t <- tab(); x <- base()
      x <- x[paste(x$group, x$species) %in% paste(t$group, t$species) & x$a > 0, , drop = FALSE]
      if (!nrow(t) || !nrow(x)) return(character(0))
      unit <- if (input$basis == "plants") "plants" else "shoots"
      noun <- c(habitat = "habitats", season = "seasons", site = "sites")[input$split]
      groups <- unique(t$group); out <- character(0); any_simple <- FALSE
      for (gr in groups) {
        tg <- t[t$group == gr, ]; xg <- x[x$group == gr, , drop = FALSE]
        A <- sum(tg$available); U <- sum(tg$used)
        lead <- if (length(groups) > 1) paste0("In ", htmltools::htmlEscape(gr), ", ") else ""
        s <- w_cap(sprintf("%s%d species were assessed: %s of %s %s were browsed (%s).", lead, nrow(tg), w_num(U), w_num(A), unit, pct_lab(U / A)))
        pr <- prep(xg); if (!pr$mixed) any_simple <- TRUE
        st <- if (length(unique(xg$species)) >= 2 && U > 0 && U < A) stat_txt(lrt(cbind(u, nu) ~ 1, cbind(u, nu) ~ species, pr$x, pr$mixed), pr$mixed) else NULL
        if (!is.null(st)) s <- paste(s, if (st$p < 0.05) sprintf("Browsing was selective: the proportion of %s browsed differed significantly among species (%s).", unit, st$txt)
                                     else if (st$p < 0.1) sprintf("There was only weak evidence that species differed in the proportion of %s browsed (%s).", unit, st$txt)
                                     else sprintf("Species did not differ significantly in the proportion of %s browsed (%s).", unit, st$txt))
        ok <- is.finite(tg$D)
        pf <- tg[ok & tg$D > 0.1, ]; pf <- pf[order(-pf$D), ]
        neu <- tg[ok & abs(tg$D) <= 0.1, ]
        av <- tg[ok & tg$D < -0.1 & tg$used > 0, ]; av <- av[order(av$D), ]
        nv <- tg[tg$used == 0, ]
        if (nrow(pf)) s <- paste(s, sprintf("The most preferred species %s %s.", if (nrow(pf) == 1) "was" else "were", w_splist(pf$species, pf$D)))
        else s <- paste(s, "No species was clearly preferred (all Jacobs' D ≤ 0.10).")
        if (nrow(neu)) s <- paste(s, sprintf("%s %s used roughly in proportion to %s availability (|D| ≤ 0.10).",
                                            w_cap(w_and(w_sp(neu$species))), if (nrow(neu) == 1) "was" else "were", if (nrow(neu) == 1) "its" else "their"))
        if (nrow(av)) s <- paste(s, sprintf("%s avoided: %s.", if (nrow(av) == 1) "One species was" else paste(nrow(av), "species were"), w_splist(av$species, av$D)))
        if (nrow(nv)) s <- paste(s, sprintf("%s never browsed (D = −1): %s.", if (nrow(nv) == 1) "One species was" else paste(nrow(nv), "species were"), w_and(w_sp(nv$species))))
        out <- c(out, s)
      }
      if (length(groups) > 1) {
        shared <- x %>% group_by(species) %>% summarise(k = n_distinct(group)) %>% filter(k == length(groups)) %>% pull(species)
        y <- x[x$species %in% shared, , drop = FALSE]
        if (length(shared) >= 2) {
          pr <- prep(y); if (!pr$mixed) any_simple <- TRUE
          rates <- y %>% group_by(group) %>% summarise(r = sum(u) / sum(a), .groups = "drop") %>% arrange(desc(r))
          g1 <- stat_txt(lrt(cbind(u, nu) ~ species, cbind(u, nu) ~ species + group, pr$x, pr$mixed), pr$mixed)
          g2 <- stat_txt(lrt(cbind(u, nu) ~ species + group, cbind(u, nu) ~ species * group, pr$x, pr$mixed), pr$mixed)
          rl <- w_and(paste0(htmltools::htmlEscape(rates$group), " (", pct_lab(rates$r), ")"))
          s <- sprintf("Comparing %s, using the %d species found in all of them: ", noun, length(shared))
          if (!is.null(g1)) s <- paste0(s, if (g1$p < 0.05) {
              if (nrow(rates) == 2) sprintf("the overall proportion of %s browsed was significantly higher in %s (%s) than in %s (%s) (%s).", unit,
                                            htmltools::htmlEscape(rates$group[1]), pct_lab(rates$r[1]), htmltools::htmlEscape(rates$group[2]), pct_lab(rates$r[2]), g1$txt)
              else sprintf("the overall proportion of %s browsed differed significantly among %s: %s (%s).", unit, noun, rl, g1$txt)
            } else sprintf("the overall proportion of %s browsed did not differ significantly among %s: %s (%s).", unit, noun, rl, g1$txt))
          if (!is.null(g2)) {
            s <- paste(s, if (g2$p < 0.05) sprintf("Species preference also differed between %s (species × %s interaction, %s): the ranking of species was not the same everywhere.", noun, input$split, g2$txt)
                          else if (g2$p < 0.1) sprintf("Species rankings tended to differ between %s, but this interaction was not significant (%s).", noun, g2$txt)
                          else sprintf("Species rankings were similar in the different %s (species × %s interaction, %s).", noun, input$split, g2$txt))
            # examples of species that switch from avoided to preferred
            tw <- t[t$species %in% shared & is.finite(t$D), ]
            sw <- tw %>% group_by(species) %>% filter(any(D > 0.1) & any(D < -0.1)) %>% ungroup()
            if (nrow(sw)) {
              ex <- unique(sw$species)[1:min(2, length(unique(sw$species)))]
              exs <- sapply(ex, function(sp) { z <- sw[sw$species == sp, ]; lo <- z[which.min(z$D), ]; hi <- z[which.max(z$D), ]
                sprintf("%s was avoided in %s (D = %s) but preferred in %s (D = %s)", w_sp(sp), htmltools::htmlEscape(lo$group), w_d(lo$D), htmltools::htmlEscape(hi$group), w_d(hi$D)) })
              s <- paste0(s, " For example, ", w_and(exs), ".")
            }
          }
          out <- c(out, s)
        }
      }
      kn <- data()$know
      if (!is.null(kn) && nrow(kn)) {
        pool <- x %>% group_by(species) %>% summarise(a = sum(a), u = sum(u), .groups = "drop") %>%
          mutate(D = jacobs(if (sum(u) > 0) u / sum(u) else NA_real_, a / sum(a)), used = u)
        out <- c(out, eco_words(as.data.frame(pool), kn, data()$bib))
      } else out <- c(out, "<span style='color:#5d6b58'>Tip: load a Species knowledge sheet (templates folder) and this box will also link the results to plant defences, palatability and leaf habit.</span>")
      if (any_simple) out <- c(out, "<span style='color:#5d6b58'>Note: these data have no plot IDs (or fewer than 5 plots), so records were treated as independent. Add a 'plot' column and the app will use a mixed model with plot as a random effect.</span>")
      out
    })
    render_words(output, "species_preference", words)
    register_downloads(output, "species_preference", tab, fig, 8, 6, input = input)
  })
)
