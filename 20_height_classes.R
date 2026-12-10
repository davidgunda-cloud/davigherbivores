plugin <- list(
  id = "height", title = "Height classes", order = 20,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("Availability sheet (shoots counted per species and height class). Share of shoots browsed in each height class, with 95% confidence intervals."),
      checkboxInput(ns("bysp"), "Show each species separately", FALSE),
      plotOutput(ns("fig"), height = "430px"),
      fig_editor(ns),
      words_box(ns),
      tableOutput(ns("tab")),
      h4("Species × height class"),
      plotOutput(ns("heat"), height = "420px"),
      h4("Preference by shoots (Jacobs' index)"),
      p("Share of all browsed shoots compared with share of all available shoots, per species."),
      tableOutput(ns("pref")),
      h4("Model"),
      verbatimTextOutput(ns("model")),
      dl_buttons(ns))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    av <- reactive({
      x <- data()$avail
      validate(need(nrow(x) > 0, "Load an Availability sheet (from the app, or your own Excel in the same layout) to use this analysis."))
      x$height_class <- factor(x$height_class, levels = hc_levels(x$height_class))
      x
    })
    tab <- reactive({
      x <- av()
      g <- if (isTRUE(input$bysp)) c("species", "height_class") else "height_class"
      x %>% group_by(across(all_of(g))) %>%
        summarise(available = sum(avail), browsed = sum(browsed), .groups = "drop") %>%
        mutate(prop = browsed / available, lo = ci_lo(browsed, available), hi = ci_hi(browsed, available))
    })
    fig <- reactive({
      t <- tab()
      p <- ggplot(t, aes(x = height_class, y = prop)) +
        geom_col(fill = DG_OCHRE) +
        geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.2) +
        geom_text(aes(label = paste0(pct_lab(prop), "  (n = ", available, ")"), y = hi), vjust = -0.7, size = 3.6, colour = "grey15") +
        scale_y_continuous(labels = pct_axis, limits = c(0, 1.08), breaks = seq(0, 1, 0.25)) +
        labs(x = "Height class (cm)", y = "Shoots browsed") + theme_dg()
      if (isTRUE(input$bysp)) p <- p + facet_wrap(~species) + theme(strip.text = element_text(face = "italic"))
      p
    })
    # output$fig is drawn by register_downloads() (applies the "Edit figure" settings)
    output$tab <- renderTable({
      t <- tab()
      out <- data.frame(`Height class (cm)` = as.character(t$height_class), `Shoots available` = t$available,
                        `Shoots browsed` = t$browsed, `% browsed` = pct_lab(t$prop),
                        `95% CI` = paste0(pct_lab(t$lo), " – ", pct_lab(t$hi)), check.names = FALSE)
      if (isTRUE(input$bysp)) out <- cbind(Species = t$species, out)
      out
    })
    output$heat <- renderPlot({
      x <- av()
      t <- x %>% group_by(species, height_class) %>%
        summarise(available = sum(avail), browsed = sum(browsed), .groups = "drop") %>%
        mutate(prop = browsed / available)
      ggplot(t, aes(x = height_class, y = species, fill = prop)) +
        geom_tile(colour = "white") +
        geom_text(aes(label = paste0(pct_lab(prop), "\n(", available, ")")), size = 3.2) +
        scale_fill_gradient(low = DG_LIGHT, high = DG_OCHRE, limits = c(0, 1), labels = pct_axis, name = "Browsed") +
        labs(x = "Height class (cm)", y = NULL) + theme_dg() +
        theme(axis.text.y = element_text(face = "italic"), panel.grid = element_blank())
    })
    output$pref <- renderTable({
      x <- av()
      t <- x %>% group_by(species) %>% summarise(available = sum(avail), browsed = sum(browsed), .groups = "drop") %>%
        mutate(p = available / sum(available), r = if (sum(browsed) > 0) browsed / sum(browsed) else NA_real_, D = jacobs(r, p)) %>%
        arrange(desc(D))
      data.frame(Species = t$species, `Shoots available` = t$available, `Shoots browsed` = t$browsed,
                 `% browsed` = pct_lab(t$browsed / t$available), `Share available` = pct_lab(t$p),
                 `Share of browsing` = pct_lab(t$r), `Jacobs D` = round(t$D, 2), check.names = FALSE)
    })
    output$model <- renderPrint({
      x <- av()
      x$height_class <- droplevels(x$height_class)
      x$not_browsed <- pmax(x$avail - x$browsed, 0)
      if (nlevels(x$height_class) < 2) return(cat("Need at least two height classes."))
      if (sum(x$browsed) == 0) return(cat("No browsed shoots yet, so no model."))
      ref <- levels(x$height_class)[1]
      zero_cls <- names(which(tapply(x$browsed, x$height_class, sum) == 0))
      n_plot <- length(unique(x$plot)); n_sp <- length(unique(x$species))
      notes <- character(0)
      use_glmm <- requireNamespace("lme4", quietly = TRUE) && n_plot >= 5
      if (use_glmm) {
        f_sp <- cbind(browsed, not_browsed) ~ height_class + (1 | plot) + (1 | species)
        f_pl <- cbind(browsed, not_browsed) ~ height_class + (1 | plot)
        m <- NULL
        if (n_sp >= 3) {
          m <- suppressMessages(suppressWarnings(lme4::glmer(f_sp, data = x, family = binomial)))
          if (as.numeric(lme4::VarCorr(m)$species[1]) < 1e-6) {
            notes <- c(notes, "The species random effect was estimated as zero (singular fit), so the model was refitted without it.")
            m <- NULL
          }
        }
        if (is.null(m)) m <- suppressMessages(suppressWarnings(lme4::glmer(f_pl, data = x, family = binomial)))
        if (lme4::isSingular(m)) notes <- c(notes, "The plot random effect is close to zero (singular fit); results are similar to a model without it.")
        m0 <- suppressMessages(suppressWarnings(update(m, . ~ . - height_class)))
        lrt <- anova(m0, m)
        chi <- lrt$Chisq[2]; df <- lrt$Df[2]; p <- lrt[["Pr(>Chisq)"]][2]
        model_lab <- paste("Binomial GLMM:", paste(deparse(formula(m)), collapse = " "))
      } else {
        m <- glm(cbind(browsed, not_browsed) ~ height_class, family = binomial, data = x)
        m0 <- glm(cbind(browsed, not_browsed) ~ 1, family = binomial, data = x)
        lrt <- anova(m0, m, test = "Chisq")
        chi <- lrt$Deviance[2]; df <- lrt$Df[2]; p <- lrt[["Pr(>Chi)"]][2]
        model_lab <- "Binomial GLM (fewer than 5 plots, so no random plot effect): cbind(browsed, not_browsed) ~ height_class"
      }

      cat("SUMMARY\n")
      cat(sprintf("Effect of height class (likelihood-ratio test): Chi-square = %.2f, df = %d, p %s\n",
                  chi, as.integer(df), fmt_p(p, eq = TRUE)))
      cat("Model:", if (use_glmm) "binomial GLMM with plot as random effect" else "binomial GLM (fewer than 5 plots)", "\n")
      for (n in notes) cat("Note:", n, "\n")

      fm <- NULL
      if (length(zero_cls)) {
        cat("\nNo browsed shoots in:", paste0(zero_cls, " cm", collapse = ", "),
            "\nOrdinary estimates for such a class are infinite (complete separation), so the odds ratios below come from",
            "\nFirth's bias-reduced logistic regression", if (use_glmm) "(without the random plot effect)" else "", "\n")
        if (requireNamespace("brglm2", quietly = TRUE)) {
          fm <- glm(cbind(browsed, not_browsed) ~ height_class, family = binomial, data = x, method = brglm2::brglmFit)
          or_tab <- or_table(fm)
        } else {
          cat("Install the brglm2 package to get these estimates: install.packages(\"brglm2\")\n")
          or_tab <- NULL
        }
      } else {
        or_tab <- or_table(m)
      }
      if (!is.null(or_tab)) {
        cat("\nOdds of a shoot being browsed, compared with", ref, "cm (odds ratio < 1 = less browsing):\n")
        print(or_tab, row.names = FALSE)
      }

      cat("\n\nFULL MODEL OUTPUT\n", model_lab, "\n\n", sep = "")
      print(summary(m))
      cat("\nLikelihood-ratio test for height class:\n")
      print(lrt)
      if (!is.null(fm)) { cat("\nFirth bias-reduced logistic regression:\n"); print(summary(fm)) }
    })

    # ---- Results in words ----
    words <- reactive({
      x <- av(); x$height_class <- droplevels(x$height_class); x$not_browsed <- pmax(x$avail - x$browsed, 0)
      t <- x %>% group_by(height_class) %>% summarise(available = sum(avail), browsed = sum(browsed), .groups = "drop") %>%
        filter(available > 0) %>% mutate(prop = browsed / available)
      if (!nrow(t)) return(character(0))
      A <- sum(t$available); U <- sum(t$browsed)
      s <- sprintf("Of %s shoots counted, %s (%s) were browsed.", w_num(A), w_num(U), pct_lab(U / A))
      if (nrow(t) >= 2) {
        hi <- t[which.max(t$prop), ]; lo <- t[which.min(t$prop), ]
        s <- paste(s, sprintf("Browsing was highest in the %s cm class (%s) and lowest in the %s cm class (%s).",
                              as.character(hi$height_class), pct_lab(hi$prop), as.character(lo$height_class), pct_lab(lo$prop)))
        z <- t$height_class[t$browsed == 0]
        if (length(z)) s <- paste(s, sprintf("No shoots were browsed in the %s cm class%s.", w_and(as.character(z)), if (length(z) > 1) "es" else ""))
        d <- diff(t$prop)
        if (nrow(t) >= 3 && all(d <= 0.005)) s <- paste(s, "The proportion browsed declined steadily from the lowest to the highest class.")
        else if (nrow(t) >= 3 && all(d >= -0.005)) s <- paste(s, "The proportion browsed increased steadily from the lowest to the highest class.")
        # test (same models as the Model section)
        st <- tryCatch({
          n_plot <- length(unique(na.omit(x$plot)))
          if (requireNamespace("lme4", quietly = TRUE) && n_plot >= 5) {
            m <- suppressMessages(suppressWarnings(lme4::glmer(cbind(browsed, not_browsed) ~ height_class + (1 | plot), data = x, family = binomial)))
            m0 <- suppressMessages(suppressWarnings(update(m, . ~ . - height_class))); a <- anova(m0, m)
            list(p = a[["Pr(>Chisq)"]][2], txt = sprintf("binomial GLMM with plot as random effect, LR χ² = %.2f, df = %d, p %s", a$Chisq[2], as.integer(a$Df[2]), fmt_p(a[["Pr(>Chisq)"]][2], eq = TRUE)))
          } else {
            m <- glm(cbind(browsed, not_browsed) ~ height_class, family = binomial, data = x)
            disp <- sum(residuals(m, type = "pearson")^2) / m$df.residual
            if (is.finite(disp) && disp > 1.2) {
              q1 <- glm(cbind(browsed, not_browsed) ~ height_class, family = quasibinomial, data = x)
              q0 <- glm(cbind(browsed, not_browsed) ~ 1, family = quasibinomial, data = x); a <- anova(q0, q1, test = "F")
              list(p = a[["Pr(>F)"]][2], txt = sprintf("quasi-binomial GLM, F(%d, %d) = %.2f, p %s", as.integer(a$Df[2]), as.integer(q1$df.residual), a$F[2], fmt_p(a[["Pr(>F)"]][2], eq = TRUE)))
            } else {
              m0 <- glm(cbind(browsed, not_browsed) ~ 1, family = binomial, data = x); a <- anova(m0, m, test = "Chisq")
              list(p = a[["Pr(>Chi)"]][2], txt = sprintf("binomial GLM, LR χ² = %.2f, df = %d, p %s", a$Deviance[2], as.integer(a$Df[2]), fmt_p(a[["Pr(>Chi)"]][2], eq = TRUE)))
            }
          }
        }, error = function(e) NULL)
        if (!is.null(st) && !is.na(st$p)) s <- paste(s, if (st$p < 0.05) sprintf("Height class had a significant effect on the proportion of shoots browsed (%s).", st$txt)
                                                   else if (st$p < 0.1) sprintf("Height class had only a weak, non-significant effect on browsing (%s).", st$txt)
                                                   else sprintf("Height class had no significant effect on the proportion of shoots browsed (%s).", st$txt))
      }
      out <- s
      sp <- x %>% group_by(species) %>% summarise(available = sum(avail), browsed = sum(browsed), .groups = "drop") %>%
        mutate(p = available / sum(available), r = if (sum(browsed) > 0) browsed / sum(browsed) else NA_real_, D = jacobs(r, p)) %>% filter(is.finite(D))
      pf <- sp[sp$D > 0.1, ]; pf <- pf[order(-pf$D), ]
      if (nrow(sp)) out <- c(out, if (nrow(pf)) sprintf("Across all height classes, the species browsed more than expected from their availability were %s.", w_splist(pf$species, pf$D))
                                  else "Across all height classes, no species was browsed clearly more than expected from its availability.")
      out
    })
    render_words(output, "height_classes", words)
    register_downloads(output, "height_classes", tab, fig, 8, 5, input = input)
  })
)
