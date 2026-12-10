# ---- Tanzania vs Hungary (or any two countries): calculations used by plugins/85_countries.R ----
# Written in base R so the numbers can be checked without Shiny.

# guess the country of a site from its name ("Makuyuni WP", "Valkó Forest (Hungary)", ...)
country_guess <- function(site) {
  s <- tolower(as.character(site))
  inpar <- sub(".*\\(([^)]+)\\)\\s*$", "\\1", as.character(site)); inpar[!grepl("\\)\\s*$", as.character(site))] <- NA
  out <- ifelse(grepl("hungar|magyar|valk|g[oö]d[oö]ll|pilis|bakony|gemenc", s), "Hungary",
         ifelse(grepl("tanzan|makuyuni|arusha|serengeti|tarangire|manyara|ngorongoro|mkomazi|ruaha|selous|nyerere|mikumi|kilimanjaro|meru|saadani|katavi|burigi", s), "Tanzania",
         ifelse(!is.na(inpar), trimws(inpar), NA_character_)))
  out
}

# plant height (cm) -> the field app's height classes
height_bin <- function(h) {
  h <- suppressWarnings(as.numeric(h))
  cut(h, c(-Inf, 50, 100, 150, 200, Inf), labels = c("0-50", "50-100", "100-150", "150-200", "200+"), right = TRUE)
}

# one row per record: country, site, plot (unique within site), species, a (units available), u (units browsed),
# height_class and part. basis: "avail" (availability sheet), "plants" (count plants) or "shoots" (plant shoot counts)
cmp_units <- function(d, basis, cmap) {
  if (basis == "avail") {
    x <- d$avail
    if (is.null(x) || !nrow(x)) return(data.frame())
    out <- data.frame(site = as.character(x$site), plotid = as.character(x$plot), season = as.character(x$season),
                      species = as.character(x$species), a = x$avail, u = x$browsed,
                      height_class = as.character(x$height_class), part = as.character(x$part), stringsAsFactors = FALSE)
  } else {
    x <- d$plants
    if (is.null(x) || !nrow(x)) return(data.frame())
    if (basis == "shoots") {
      x <- x[!is.na(x$shootsTotal) & x$shootsTotal > 0, , drop = FALSE]
      if (!nrow(x)) return(data.frame())
      a <- x$shootsTotal; u <- ifelse(x$used, ifelse(is.na(x$shootsBrowsed), 0, x$shootsBrowsed), 0); u <- pmin(u, a)
    } else { a <- rep(1L, nrow(x)); u <- as.integer(x$used) }
    out <- data.frame(site = as.character(x$site), plotid = as.character(x$plot), season = as.character(x$season),
                      species = as.character(x$species), a = a, u = u,
                      height_class = as.character(height_bin(x$height)), part = ifelse(x$used, as.character(x$parts), NA),
                      stringsAsFactors = FALSE)
    for (m in c("browseMin", "browseMax", "height")) out[[m]] <- if (m %in% names(x)) x[[m]] else NA_real_
  }
  out$site[is.na(out$site) | out$site == ""] <- "Site not given"
  out$country <- unname(cmap[out$site])
  out <- out[!is.na(out$country) & out$country != "" & out$country != "Leave out" & !is.na(out$species) & out$a > 0, , drop = FALSE]
  out$plot <- ifelse(is.na(out$plotid) | out$plotid == "", NA_character_, paste(out$site, out$plotid, sep = " | "))
  out
}

# binomial model comparison f0 vs f1: GLMM with (1 | plot) when there are >= 5 plots, otherwise GLM + quasi-binomial check
cmp_lrt <- function(f0, f1, x) {
  x$nu <- pmax(x$a - x$u, 0)
  n_plot <- length(unique(stats::na.omit(x$plot)))
  # mixed model only when every row has a plot ID: dropping rows without one could remove a whole country
  mixed <- requireNamespace("lme4", quietly = TRUE) && n_plot >= 5 && !anyNA(x$plot)
  tryCatch({
    if (mixed) {
      ctl <- lme4::glmerControl(optimizer = "bobyqa")
      m0 <- suppressWarnings(suppressMessages(lme4::glmer(stats::update(f0, . ~ . + (1 | plot)), family = stats::binomial, data = x, control = ctl)))
      m1 <- suppressWarnings(suppressMessages(lme4::glmer(stats::update(f1, . ~ . + (1 | plot)), family = stats::binomial, data = x, control = ctl)))
      a <- suppressWarnings(stats::anova(m0, m1))
      list(mixed = TRUE, n_plot = n_plot, chisq = a$Chisq[2], df = a$Df[2], p = a[["Pr(>Chisq)"]][2])
    } else {
      m0 <- stats::glm(f0, family = stats::binomial, data = x); m1 <- stats::glm(f1, family = stats::binomial, data = x)
      a <- stats::anova(m0, m1, test = "Chisq")
      disp <- sum(stats::residuals(m1, type = "pearson")^2) / max(1, m1$df.residual)
      q0 <- stats::glm(f0, family = stats::quasibinomial, data = x); q1 <- stats::glm(f1, family = stats::quasibinomial, data = x)
      qa <- stats::anova(q0, q1, test = "F")
      list(mixed = FALSE, n_plot = n_plot, chisq = a$Deviance[2], df = a$Df[2], p = a[["Pr(>Chi)"]][2], disp = disp,
           qF = qa$F[2], qdf2 = q1$df.residual, qp = qa[["Pr(>F)"]][2])
    }
  }, error = function(e) list(error = conditionMessage(e)))
}
# the result as one short phrase for the text, using the overdispersion-corrected test when needed
cmp_stat <- function(r) {
  if (is.null(r) || !is.null(r$error) || is.null(r$p) || is.na(r$p)) return(NULL)
  if (isTRUE(r$mixed)) return(list(p = r$p, txt = sprintf("binomial GLMM with plot as random effect, LR χ² = %.2f, df = %d, p %s", r$chisq, as.integer(r$df), fmt_p(r$p, eq = TRUE))))
  if (!is.null(r$disp) && is.finite(r$disp) && r$disp > 1.2 && !is.null(r$qF) && is.finite(r$qF))
    return(list(p = r$qp, txt = sprintf("quasi-binomial GLM, F(%d, %d) = %.2f, p %s", as.integer(r$df), as.integer(r$qdf2), r$qF, fmt_p(r$qp, eq = TRUE))))
  list(p = r$p, txt = sprintf("binomial GLM, LR χ² = %.2f, df = %d, p %s", r$chisq, as.integer(r$df), fmt_p(r$p, eq = TRUE)))
}
cmp_print <- function(label, r) {
  if (!is.null(r$error)) return(cat(label, ": model could not be fitted (", r$error, ")\n", sep = ""))
  cat(label, ":\n  ", if (isTRUE(r$mixed)) paste0("Binomial GLMM, random intercept for plot (", r$n_plot, " plots)") else "Binomial GLM (plot IDs missing for some rows or fewer than 5 plots,\n  so rows are treated as independent)",
      "\n  LR chi-square = ", round(r$chisq, 2), ", df = ", r$df, ", p ", fmt_p(r$p, eq = TRUE), "\n", sep = "")
  if (!is.null(r$disp) && is.finite(r$disp) && !is.null(r$qF) && is.finite(r$qF))
    cat("  overdispersion = ", round(r$disp, 2), "; quasi-binomial F(", r$df, ", ", r$qdf2, ") = ", round(r$qF, 2), ", p ", fmt_p(r$qp, eq = TRUE),
        if (r$disp > 1.2) "  <- report this one" else "", "\n", sep = "")
}

# totals per country and per site, with Wilson 95% CI
cmp_overall <- function(x) {
  g <- function(by) {
    a <- stats::aggregate(cbind(a, u, n = 1) ~ ., data = x[, c(by, "a", "u"), drop = FALSE], FUN = sum)
    a$rate <- a$u / a$a; a$lo <- ci_lo(a$u, a$a); a$hi <- ci_hi(a$u, a$a); a
  }
  list(country = g("country"), site = g(c("country", "site")))
}

# taxon of each species: family (from the knowledge sheet), genus (first word) or species
cmp_taxon <- function(species, level, know = NULL) {
  sp <- trimws(as.character(species))
  if (level == "species") return(sp)
  genus <- sub("\\s.*$", "", sp)
  if (level == "genus") return(ifelse(grepl("^[A-Z]", genus), genus, sp))
  key <- function(v) tolower(gsub("\\s+", " ", trimws(gsub("\\([^)]*\\)", "", v))))
  fam <- rep(NA_character_, length(sp))
  if (!is.null(know) && nrow(know) && "family" %in% names(know)) {
    k <- know[!is.na(know$family) & nzchar(trimws(know$family)), , drop = FALSE]
    fam <- k$family[match(key(sp), key(k$species))]
    # species not in the sheet: take the family of another species of the same genus
    kg <- sub("\\s.*$", "", key(k$species)); miss <- is.na(fam)
    fam[miss] <- k$family[match(tolower(genus[miss]), kg)]
  }
  ifelse(is.na(fam), "Family unknown", trimws(fam))
}

# Jacobs' D per taxon in each country; shared = taxon present in every country
cmp_taxa <- function(x, level, know = NULL, minn = 1) {
  x$taxon <- cmp_taxon(x$species, level, know)
  t <- stats::aggregate(cbind(records = 1, a, u) ~ country + taxon, data = x[, c("country", "taxon", "a", "u")], FUN = sum)
  t <- do.call(rbind, lapply(split(t, t$country), function(z) {
    z$p_avail <- z$a / sum(z$a); z$r_use <- if (sum(z$u) > 0) z$u / sum(z$u) else NA_real_
    z$D <- jacobs(z$r_use, z$p_avail); z$rate <- z$u / z$a; z }))
  t <- t[t$records >= minn, , drop = FALSE]
  nct <- length(unique(x$country))
  sh <- setdiff(names(which(table(t$taxon) == nct)), "Family unknown")
  t$shared <- t$taxon %in% sh
  rownames(t) <- NULL
  t[order(!t$shared, t$taxon, t$country), ]
}

# % browsed per country x height class
cmp_height <- function(x) {
  y <- x[!is.na(x$height_class) & x$height_class != "", , drop = FALSE]
  if (!nrow(y)) return(data.frame())
  t <- stats::aggregate(cbind(records = 1, a, u) ~ country + height_class, data = y[, c("country", "height_class", "a", "u")], FUN = sum)
  t$rate <- t$u / t$a; t$lo <- ci_lo(t$u, t$a); t$hi <- ci_hi(t$u, t$a)
  t$height_class <- factor(t$height_class, levels = hc_levels(t$height_class))
  t[order(t$country, t$height_class), ]
}

# share of browsing records in which each plant part was eaten, per country
cmp_parts <- function(x) {
  y <- x[x$u > 0 & !is.na(x$part) & nzchar(trimws(x$part)), , drop = FALSE]
  if (!nrow(y)) return(data.frame())
  long <- do.call(rbind, lapply(seq_len(nrow(y)), function(i) {
    p <- unique(split_parts(gsub("_", " ", y$part[i]))); if (!length(p)) return(NULL)
    data.frame(country = y$country[i], part = p, stringsAsFactors = FALSE) }))
  if (is.null(long) || !nrow(long)) return(data.frame())
  n_rec <- tapply(y$country, y$country, length)
  t <- as.data.frame(table(country = long$country, part = long$part), stringsAsFactors = FALSE)
  names(t)[3] <- "records"
  t$browsing_records <- as.integer(n_rec[t$country]); t$share <- t$records / t$browsing_records
  t[order(t$country, -t$share), ]
}
# chi-square of country x part (Monte Carlo p when expected counts are small)
cmp_parts_test <- function(t) {
  if (!nrow(t)) return(NULL)
  m <- tapply(t$records, list(t$part, t$country), sum); m[is.na(m)] <- 0
  m <- m[rowSums(m) > 0, , drop = FALSE]
  if (nrow(m) < 2 || ncol(m) < 2) return(NULL)
  ct <- suppressWarnings(stats::chisq.test(m)); mc <- any(ct$expected < 5)
  if (mc) { set.seed(1); ct <- stats::chisq.test(m, simulate.p.value = TRUE, B = 5000) }
  list(stat = unname(ct$statistic), df = if (mc) NA else unname(ct$parameter), p = ct$p.value, mc = mc)
}

# ---- "Results in words" for the comparison (all four parts, whatever figure is shown) ----
cmp_words <- function(x, basis, level = "family", know = NULL, minn = 1) {
  esc <- function(v) (if (requireNamespace("htmltools", quietly = TRUE)) htmltools::htmlEscape(v) else v)
  unit <- if (basis == "plants") "plants" else "shoots"
  ctys <- sort(unique(x$country)); out <- character(0)
  sites_of <- function(cn) unique(sub(paste0("\\s*\\(", cn, "\\)$"), "", x$site[x$country == cn]))   # "Makuyuni (Tanzania)" -> "Makuyuni"
  # 1. overall browsing
  o <- cmp_overall(x)$country; o <- o[order(-o$rate), ]
  s <- sprintf("The comparison uses %s records from %s. ", w_num(nrow(x)),
               w_and(sapply(ctys, function(cn) sprintf("%s (%s)", esc(cn), w_and(esc(sites_of(cn)))))))
  s <- paste0(s, w_cap(w_and(sprintf("%s of %s %s were browsed in %s", pct_lab(o$rate), w_num(o$a), unit, esc(o$country)))), ".")
  st <- if (length(ctys) >= 2 && sum(x$u) > 0 && sum(x$u) < sum(x$a)) cmp_stat(cmp_lrt(cbind(u, nu) ~ 1, cbind(u, nu) ~ country, x)) else NULL
  if (!is.null(st)) s <- paste(s, if (st$p < 0.05) {
      if (nrow(o) == 2) sprintf("Browsing was significantly higher in %s than in %s (%s).", esc(o$country[1]), esc(o$country[2]), st$txt)
      else sprintf("The proportion of %s browsed differed significantly between countries (%s).", unit, st$txt)
    } else sprintf("The proportion of %s browsed did not differ significantly between countries (%s).", unit, st$txt))
  nsite <- table(unique(x[, c("country", "site")])$country)
  if (any(nsite < 3)) s <- paste(s, sprintf("<span style='color:#5d6b58'>Note: %s represented by only %s, so a difference between countries cannot be separated from differences between the study sites themselves (vegetation, browser community, season of sampling). Present it as a comparison of the study areas rather than of the countries as a whole.</span>",
                                            if (all(nsite == 1)) "each country is" else "the countries are", if (all(nsite == 1)) "one study site" else w_and(sprintf("%d site%s in %s", as.integer(nsite), ifelse(nsite == 1, "", "s"), esc(names(nsite))))))
  sea <- tapply(x$season, x$country, function(v) paste(sort(unique(stats::na.omit(v))), collapse = ", "))
  if (all(nzchar(sea))) s <- paste(s, sprintf("Seasons included: %s.", w_and(sprintf("%s – %s", esc(names(sea)), esc(sea)))))
  out <- c(out, s)
  # 2. preference by taxon
  t <- cmp_taxa(x, level, know, minn); lvl <- c(family = "families", genus = "genera", species = "species")[level]
  t <- t[t$taxon != "Family unknown", , drop = FALSE]
  if (!nrow(t) && level == "family")
    out <- c(out, "<span style='color:#5d6b58'>Preference by family: load the Species knowledge sheet with the Family column filled in, or choose 'Genus' under 'Compare preference at the level of'.</span>")
  if (nrow(t)) {
    nt <- tapply(t$taxon, t$country, function(v) length(unique(v)))
    sh <- unique(t$taxon[t$shared])
    s <- sprintf("Preference by %s (Jacobs' D within each country): %s; %d %s occurred in both.", sub("ies$", "y", sub("era$", "us", lvl)),
                 w_and(sprintf("%d %s in %s", as.integer(nt), lvl, esc(names(nt)))), length(sh), if (length(sh) == 1) sub("ies$", "y", sub("era$", "us", sub("species", "species", lvl))) else lvl)
    tw <- if (length(sh)) stats::reshape(t[t$shared, c("country", "taxon", "D")], idvar = "taxon", timevar = "country", direction = "wide") else NULL
    fmt_tx <- function(v) if (level == "species" || level == "genus") w_sp(v) else esc(v)
    if (!is.null(tw) && length(ctys) == 2) {
      d1 <- tw[[paste0("D.", ctys[1])]]; d2 <- tw[[paste0("D.", ctys[2])]]
      both_p <- tw$taxon[d1 > 0.1 & d2 > 0.1]; both_a <- tw$taxon[d1 < -0.1 & d2 < -0.1]
      sw <- tw$taxon[(d1 > 0.1 & d2 < -0.1) | (d1 < -0.1 & d2 > 0.1)]
      if (length(both_p)) s <- paste(s, sprintf("Preferred in both countries: %s.", w_and(fmt_tx(both_p))))
      if (length(both_a)) s <- paste(s, sprintf("Avoided in both: %s.", w_and(fmt_tx(both_a))))
      if (length(sw)) s <- paste(s, sprintf("Preferred in one country but avoided in the other: %s.", w_and(sapply(sw, function(k) {
        i <- which(tw$taxon == k); sprintf("%s (D = %s in %s, %s in %s)", fmt_tx(k), w_d(d1[i]), esc(ctys[1]), w_d(d2[i]), esc(ctys[2])) }))))
      ok <- is.finite(d1) & is.finite(d2)
      if (sum(ok) >= 5) {
        ct <- suppressWarnings(stats::cor.test(d1[ok], d2[ok], method = "spearman", exact = FALSE))
        s <- paste(s, sprintf("Across the %d shared %s, preference in %s and %s was %s (Spearman's ρ = %.2f, p %s).", sum(ok), lvl, esc(ctys[1]), esc(ctys[2]),
                              if (ct$p.value < 0.05 && ct$estimate > 0) "significantly positively correlated: browsers in both areas ranked them similarly"
                              else if (ct$p.value < 0.05) "significantly negatively correlated: what was preferred in one area tended to be avoided in the other"
                              else "not significantly correlated", ct$estimate, fmt_p(ct$p.value, eq = TRUE)))
      }
      y <- x; y$taxon <- cmp_taxon(y$species, level, know); y <- y[y$taxon %in% sh, , drop = FALSE]
      if (length(sh) >= 2) {
        g2 <- cmp_stat(cmp_lrt(cbind(u, nu) ~ taxon + country, cbind(u, nu) ~ taxon * country, y))
        if (!is.null(g2)) s <- paste(s, if (g2$p < 0.05) sprintf("The countries differed in which of the shared %s were browsed most (%s × country interaction, %s).", lvl, sub("ies$", "y", sub("era$", "us", lvl)), g2$txt)
                                     else sprintf("The shared %s were browsed in a similar pattern in both countries (%s × country interaction, %s).", lvl, sub("ies$", "y", sub("era$", "us", lvl)), g2$txt))
      }
    } else if (!length(sh)) {
      top <- sapply(ctys, function(cn) { z <- t[t$country == cn & is.finite(t$D) & t$D > 0.1, ]; z <- z[order(-z$D), ]
        if (!nrow(z)) sprintf("no clearly preferred %s in %s", lvl, esc(cn)) else sprintf("in %s %s", esc(cn), w_and(sprintf("%s (D = %s)", fmt_tx(z$taxon[1:min(3, nrow(z))]), w_d(z$D[1:min(3, nrow(z))])))) })
      s <- paste(s, sprintf("The most preferred %s were %s.", lvl, paste(top, collapse = "; ")))
      if (level != "family") s <- paste(s, "Because the floras hardly overlap at this level, compare at family level (load the Species knowledge sheet with the Family column filled in).")
    }
    if (level == "family" && any(cmp_taxon(x$species, "family", know) == "Family unknown"))
      s <- paste(s, "<span style='color:#5d6b58'>Some species have no family yet: add them to the Species knowledge sheet.</span>")
    out <- c(out, s)
  }
  # 3. height classes
  h <- cmp_height(x)
  if (nrow(h) && length(unique(h$country)) >= 2) {
    pk <- sapply(ctys, function(cn) { z <- h[h$country == cn, ]; if (!nrow(z)) return(NA); sprintf("%s cm in %s (%s)", z$height_class[which.max(z$rate)], esc(cn), pct_lab(max(z$rate))) })
    s <- sprintf("By height class, browsing was highest at %s.", w_and(stats::na.omit(pk)))
    y <- x[!is.na(x$height_class) & x$height_class != "", , drop = FALSE]
    g <- if (length(unique(y$height_class)) >= 2) cmp_stat(cmp_lrt(cbind(u, nu) ~ country + height_class, cbind(u, nu) ~ country * height_class, y)) else NULL
    if (!is.null(g)) s <- paste(s, if (g$p < 0.05) sprintf("The vertical pattern of browsing differed between the countries (country × height class interaction, %s), which may reflect differences in browser size (e.g. giraffe versus deer).", g$txt)
                               else sprintf("The vertical pattern of browsing was similar in both countries (country × height class interaction, %s).", g$txt))
    out <- c(out, s)
  }
  # 4. browse height measured on plants
  if ("browseMax" %in% names(x)) {
    b <- x[is.finite(x$browseMax) & x$u > 0, , drop = FALSE]
    nb <- table(b$country)
    if (length(nb) == 2 && all(nb >= 3)) {
      md <- tapply(b$browseMax, b$country, stats::median)
      wt <- suppressWarnings(stats::wilcox.test(browseMax ~ country, data = b, exact = FALSE))
      out <- c(out, sprintf("The highest browsed point on browsed plants had a median of %s (Wilcoxon rank-sum test, W = %s, p %s).",
                            w_and(sprintf("%s cm in %s (n = %d)", round(md), esc(names(md)), as.integer(nb[names(md)]))), w_num(wt$statistic), fmt_p(wt$p.value, eq = TRUE)))
    }
  }
  # 5. plant parts
  pt <- cmp_parts(x)
  if (nrow(pt) && length(unique(pt$country)) >= 2) {
    top <- sapply(ctys, function(cn) { z <- pt[pt$country == cn & pt$records > 0, ]; if (!nrow(z)) return(NA)
      sprintf("in %s %s", esc(cn), w_and(sprintf("%s (%s)", tolower(z$part[1:min(2, nrow(z))]), pct_lab(z$share[1:min(2, nrow(z))])))) })
    s <- sprintf("Plant parts eaten (share of browsing records): %s.", paste(stats::na.omit(top), collapse = "; "))
    m <- tapply(pt$records, list(pt$part, pt$country), sum)
    if (!any(rowSums(m > 0) == ncol(m))) s <- paste(s, "The two countries were recorded with different part categories, so they can't be compared statistically. Use the same categories (e.g. leaves, shoots / twigs, bark) in both.")
    else { ct <- cmp_parts_test(pt)
      if (!is.null(ct)) s <- paste(s, sprintf("The parts eaten %s between countries (chi-square test%s, χ² = %.1f%s, p %s).", if (ct$p < 0.05) "differed significantly" else "did not differ significantly",
                                              if (ct$mc) " with Monte Carlo p-value" else "", ct$stat, if (ct$mc) "" else sprintf(", df = %d", as.integer(ct$df)), fmt_p(ct$p, eq = TRUE))) }
    one <- names(which(colSums(m > 0) == 1))
    if (length(one)) s <- paste(s, sprintf("<span style='color:#5d6b58'>Note: only one part category was recorded in %s, so this difference partly reflects how parts were recorded rather than what the animals ate.</span>", w_and(esc(one))))
    out <- c(out, s)
  }
  out
}
