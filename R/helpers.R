# Shared helpers for the analysis plug-ins.

# Jacobs (1974) selectivity index: r = share of use, p = share of availability
jacobs <- function(r, p) { d <- r + p - 2 * r * p; ifelse(is.na(d) | d == 0, NA_real_, (r - p) / d) }

fmt_p <- function(p, eq = FALSE) {
  s <- ifelse(is.na(p), "–", ifelse(p < 0.001, "< 0.001", sprintf("%.3f", p)))
  if (eq) ifelse(is.na(p) | p < 0.001, s, paste("=", s)) else s
}

# odds ratios with 95% Wald CI for the height_class terms of a glm or glmer fit
or_table <- function(fit) {
  co <- summary(fit)$coefficients
  co <- co[grepl("^height_class", rownames(co)), , drop = FALSE]
  est <- co[, 1]; se <- co[, 2]; p <- co[, 4]
  data.frame(`Height class (cm)` = sub("^height_class", "", rownames(co)),
             `Odds ratio` = sprintf("%.2f", exp(est)),
             `95% CI` = sprintf("%.2f – %.2f", exp(est - 1.96 * se), exp(est + 1.96 * se)),
             p = fmt_p(p), check.names = FALSE)
}

pct_lab <- function(x) ifelse(is.na(x), "–", paste0(round(100 * x), "%"))
pct_axis <- function(v) paste0(round(100 * v), "%")

# Wilson 95% confidence interval for a proportion x/n
ci_lo <- function(x, n) { p <- x / n; z <- 1.96; d <- 1 + z^2 / n; pmax(0, (p + z^2 / (2 * n) - z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d) }
ci_hi <- function(x, n) { p <- x / n; z <- 1.96; d <- 1 + z^2 / n; pmin(1, (p + z^2 / (2 * n) + z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2))) / d) }

DG_GREEN <- "#2f5d3a"; DG_OCHRE <- "#b5761b"; DG_LIGHT <- "#f3efe4"
theme_dg <- function() {
  theme_bw(base_size = 13) +
    theme(panel.grid.minor = element_blank(), strip.background = element_rect(fill = "#e3e9dc"),
          plot.background = element_rect(fill = "white", colour = NA))
}

# "leaves; shoots" or "Leaves, Shoots / twigs" -> one value per row (long)
split_parts <- function(x) {
  x <- tolower(trimws(unlist(strsplit(as.character(x[!is.na(x)]), "[;,]"))))
  x <- x[x != ""]
  lab <- c(leaves = "Leaves", shoots = "Shoots / twigs", "shoots / twigs" = "Shoots / twigs", bark = "Bark",
           flowers = "Flowers", fruits = "Fruits / pods", "fruits / pods" = "Fruits / pods", whole = "Whole plant", "whole plant" = "Whole plant")
  ifelse(x %in% names(lab), lab[x], tools::toTitleCase(x))
}

# Table + figure download buttons; every plug-in uses the ids dl_tab and dl_fig
# ---- download buttons + "Edit figure" panel (shared by every tab) --------------------------
# put fig_editor(ns) right under the figure, dl_buttons(ns) at the bottom of the tab
fig_editor <- function(ns) {
  tags$details(class = "figedit", style = "margin: 6px 0 14px 0; padding: 8px 12px; background: #fafaf5; border: 1px solid #dde3d6; border-radius: 6px;",
      tags$summary(style = "cursor: pointer; font-weight: 600;", "Edit and download this figure (axis titles, font, size)"),
      p(style = "color:#5d6b58; margin-top:6px;", "Type, then click outside the box (or wait a moment): the figure above updates. Leave a box empty to keep the default."),
      fluidRow(
        column(4, textInput(ns("fe_title"), "Figure title", "")),
        column(4, textInput(ns("fe_x"), "Horizontal axis title", "")),
        column(4, textInput(ns("fe_y"), "Vertical axis title", ""))),
      fluidRow(
        column(3, textInput(ns("fe_legend"), "Legend title", "")),
        column(3, selectInput(ns("fe_legpos"), "Legend position", c("Default" = "default", "Bottom" = "bottom", "Right" = "right",
                                                                   "Top" = "top", "Left" = "left", "No legend" = "none"))),
        column(3, numericInput(ns("fe_size"), "Font size (pt)", NA, min = 6, max = 30, step = 1)),
        column(3, selectInput(ns("fe_font"), "Font", c("Default (sans)" = "", "Times / serif" = "serif", "Arial / sans" = "sans", "Courier / mono" = "mono")))),
      fluidRow(
        column(3, numericInput(ns("fe_angle"), "Horizontal axis labels: angle", NA, min = 0, max = 90, step = 15)),
        column(3, checkboxInput(ns("fe_bw"), "Black-and-white background (no grey strips)", FALSE)),
        column(3, checkboxInput(ns("fe_grid"), "Remove grid lines", FALSE)),
        column(3, checkboxInput(ns("fe_bold"), "Bold axis titles", FALSE))),
      tags$b("Download size"),
      fluidRow(
        column(3, numericInput(ns("fe_w"), "Width (cm)", NA, min = 3, max = 60, step = 0.5)),
        column(3, numericInput(ns("fe_h"), "Height (cm)", NA, min = 3, max = 60, step = 0.5)),
        column(3, numericInput(ns("fe_dpi"), "Resolution (dpi)", 300, min = 72, max = 1200, step = 50)),
        column(3, selectInput(ns("fe_fmt"), "File type", c("PNG" = "png", "TIFF (journals)" = "tiff", "PDF (vector)" = "pdf", "JPEG" = "jpeg")))),
      downloadButton(ns("dl_fig"), "Download figure"))
}
dl_buttons <- function(ns) div(class = "dl", downloadButton(ns("dl_tab"), "Table (CSV)"))

has_txt <- function(x) !is.null(x) && length(x) == 1 && !is.na(x) && nzchar(trimws(x))
has_num <- function(x) !is.null(x) && length(x) == 1 && !is.na(x)

# apply the "Edit figure" settings to a ggplot
style_fig <- function(p, input) {
  if (!inherits(p, "ggplot") || is.null(input)) return(p)
  flipped <- inherits(p$coordinates, "CoordFlip")
  if (has_txt(input$fe_title)) p <- p + ggtitle(input$fe_title)
  if (has_txt(input$fe_x)) p <- p + (if (flipped) labs(y = input$fe_x) else labs(x = input$fe_x))
  if (has_txt(input$fe_y)) p <- p + (if (flipped) labs(x = input$fe_y) else labs(y = input$fe_y))
  if (has_txt(input$fe_legend)) p <- p + labs(fill = input$fe_legend, colour = input$fe_legend)
  if (isTRUE(input$fe_bw)) p <- p + theme(strip.background = element_rect(fill = "white"))
  if (isTRUE(input$fe_grid)) p <- p + theme(panel.grid = element_blank())
  if (isTRUE(input$fe_bold)) p <- p + theme(axis.title = element_text(face = "bold"))
  if (has_txt(input$fe_legpos) && input$fe_legpos != "default") p <- p + theme(legend.position = input$fe_legpos)
  if (has_num(input$fe_angle)) {
    a <- input$fe_angle
    p <- p + theme(axis.text.x = element_text(angle = a, hjust = if (a == 0) 0.5 else 1, vjust = if (a == 90) 0.5 else 1))
  }
  txt_args <- list()
  if (has_num(input$fe_size)) txt_args$size <- input$fe_size
  if (has_txt(input$fe_font)) txt_args$family <- input$fe_font
  if (length(txt_args)) p <- p + theme(text = do.call(element_text, txt_args))
  p
}

register_downloads <- function(output, name, tab_fun, fig_fun, w = 8, h = 5, input = NULL) {
  if (is.null(input)) {                                   # the tab's own inputs
    pf <- parent.frame()
    if (exists("input", envir = pf, inherits = FALSE)) input <- get("input", envir = pf, inherits = FALSE)
  }
  # debounce typing so the figure redraws once you pause, not on every letter
  fe_ids <- c("fe_title", "fe_x", "fe_y", "fe_legend", "fe_legpos", "fe_size", "fe_font", "fe_angle", "fe_bw", "fe_grid", "fe_bold")
  settings <- if (!is.null(input)) debounce(reactive(setNames(lapply(fe_ids, function(i) input[[i]]), fe_ids)), 700) else function() NULL
  styled <- function() style_fig(fig_fun(), settings())
  # remember this tab's figure and table for the one-click Word report
  dom <- shiny::getDefaultReactiveDomain()
  if (!is.null(dom)) assign(paste0("rep_", name), list(fig = styled, tab = tab_fun, w = w, h = h), envir = dom$userData)
  output$fig <- renderPlot(styled())   # the tab's main figure, with the edits applied
  output$dl_tab <- downloadHandler(filename = function() paste0(name, "_", Sys.Date(), ".csv"),
                                   content = function(f) readr::write_csv(tab_fun(), f))
  output$dl_fig <- downloadHandler(
    filename = function() paste0(name, "_", Sys.Date(), ".", if (!is.null(input) && has_txt(input$fe_fmt)) input$fe_fmt else "png"),
    content = function(f) {
      wcm <- if (!is.null(input) && has_num(input$fe_w)) input$fe_w else w * 2.54
      hcm <- if (!is.null(input) && has_num(input$fe_h)) input$fe_h else h * 2.54
      dpi <- if (!is.null(input) && has_num(input$fe_dpi)) input$fe_dpi else 300
      fmt <- if (!is.null(input) && has_txt(input$fe_fmt)) input$fe_fmt else "png"
      args <- list(filename = f, plot = styled(), width = wcm, height = hcm, units = "cm", device = fmt)
      if (fmt != "pdf") args$dpi <- dpi
      if (fmt == "tiff") args$compression <- "lzw"
      if (fmt == "pdf" && isTRUE(capabilities("cairo"))) args$device <- grDevices::cairo_pdf   # keeps special characters in PDFs
      do.call(ggsave, args)
    })
}

# Every .R file in the plugins folder that defines `plugin` becomes a tab.
load_plugins <- function(dir) {
  ps <- list()
  for (f in sort(list.files(dir, pattern = "\\.R$", full.names = TRUE))) {
    e <- new.env(parent = globalenv())
    ok <- tryCatch({ sys.source(f, envir = e); TRUE },
                   error = function(err) { message("Plug-in ", basename(f), " could not load: ", conditionMessage(err)); FALSE })
    if (ok && exists("plugin", envir = e, inherits = FALSE)) ps[[length(ps) + 1]] <- get("plugin", envir = e)
  }
  ord <- vapply(ps, function(p) if (is.null(p$order)) 99 else p$order, 0)
  ps[order(ord)]
}

# ---- "Results in words": automatic plain-language summary (shared by the tabs) ----------------
words_box <- function(ns) {
  div(style = "margin: 6px 0 16px 0; padding: 12px 16px; background: #f4f7ef; border-left: 5px solid #2f5d3a; border-radius: 6px;",
      tags$b(style = "font-size: 1.05em;", "Results in words"),
      uiOutput(ns("words")),
      p(class = "help-block", style = "margin-bottom:6px;", "Written automatically from the data and settings shown above. Check it before you use it in a thesis or paper."),
      downloadButton(ns("dl_words"), "Download text (.txt)"))
}
render_words <- function(output, name, fun0) {
  dom <- shiny::getDefaultReactiveDomain()
  if (!is.null(dom)) assign(paste0("words_", name), fun0, envir = dom$userData)   # for the Word report
  fun <- function() tryCatch(fun0(), error = function(e) {
    if (inherits(e, "shiny.silent.error") || inherits(e, "validation")) stop(e)   # 'load a file first' messages
    paste0("<span style='color:#9b2c2c'>The text could not be written for this data (", htmltools::htmlEscape(conditionMessage(e)),
           "). The figure and tables above are not affected. Please send a screenshot of this message.</span>")
  })
  output$words <- renderUI({
    paras <- fun()
    if (!length(paras)) return(p(class = "help-block", "Nothing to describe yet."))
    tagList(lapply(paras, function(x) p(style = "margin: 8px 0; line-height: 1.5;", HTML(gsub("<(?![/a-zA-Z])", "&lt;", x, perl = TRUE)))))
  })
  output$dl_words <- downloadHandler(filename = function() paste0(name, "_results_in_words_", Sys.Date(), ".txt"),
    content = function(f) writeLines(gsub("&amp;", "&", gsub("&gt;", ">", gsub("&lt;", "<", gsub("<[^>]+>", "", gsub("<(?![/a-zA-Z])", "&lt;", fun(), perl = TRUE))))), f, useBytes = TRUE))
}
# small text helpers
w_and <- function(x) { x <- as.character(x); n <- length(x)
  if (n == 0) "" else if (n == 1) x else paste0(paste(x[-n], collapse = ", "), " and ", x[n]) }
w_sp <- function(sp) paste0("<i>", htmltools::htmlEscape(sp), "</i>")
w_num <- function(x) format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
w_d <- function(x) sub("^-", "−", sprintf("%.2f", x))
w_cap <- function(s) paste0(toupper(substr(s, 1, 1)), substr(s, 2, nchar(s)))
# list species with their D values: "A (D = 0.31), B (0.28) and C (0.27)"
w_splist <- function(sp, d, max = 4) {
  k <- min(length(sp), max); if (!k) return("")
  items <- paste0(w_sp(sp[1:k]), " (", ifelse(seq_len(k) == 1, "D = ", ""), w_d(d[1:k]), ")")
  s <- w_and(items); if (length(sp) > max) s <- paste0(s, " and ", length(sp) - max, " more")
  s
}


# ---- Ecological interpretation from the researcher's species knowledge sheet --------------------
# sp: data.frame(species, D, used); know: the knowledge sheet. Returns paragraphs (character).
eco_words <- function(sp, know, bib = NULL) {
  if (is.null(know) || !nrow(know) || !nrow(sp)) return(character(0))
  key <- function(x) tolower(gsub("\\s+", " ", trimws(gsub("\\([^)]*\\)", "", x))))
  k <- know[!duplicated(key(know$species)), , drop = FALSE]
  sp <- sp[is.finite(sp$D), , drop = FALSE]
  m <- merge(transform(sp, key = key(species)), transform(k[, setdiff(names(k), "species")], key = key(k$species)), by = "key")
  head <- "<b>Ecological interpretation</b> (based on your species knowledge sheet):"
  if (!nrow(m)) return(paste(head, "none of the species analysed here is in the knowledge sheet. Check that species names are spelled the same way."))
  m$grp <- ifelse(m$D > 0.1, "pref", ifelse(m$used == 0 | m$D < -0.1, "avoid", "neutral"))
  known <- function(x) !is.na(x) & !tolower(trimws(x)) %in% c("", "unknown", "?", "na")
  armed <- function(x) known(x) & !tolower(trimws(x)) %in% c("none", "none known", "no", "absent", "unarmed")
  out <- sprintf("%s the sheet covers %d of the %d species analysed.", head, nrow(m), nrow(sp))
  # defence: compare preferred with avoided / never browsed
  defence <- function(col, label, what) {
    z <- m[known(m[[col]]) & m$grp != "neutral", , drop = FALSE]
    zp <- z[z$grp == "pref", ]; za <- z[z$grp == "avoid", ]
    if (!nrow(zp) || !nrow(za)) return("")
    ap <- sum(armed(zp[[col]])); aa <- sum(armed(za[[col]]))
    pp <- ap / nrow(zp); pa <- aa / nrow(za)
    s <- sprintf("%s: %d of %d preferred species and %d of %d avoided or never-browsed species have %s.", label, ap, nrow(zp), aa, nrow(za), what)
    ft <- if (nrow(zp) >= 3 && nrow(za) >= 3) tryCatch(fisher.test(matrix(c(ap, nrow(zp) - ap, aa, nrow(za) - aa), 2))$p.value, error = function(e) NA) else NA
    pt <- if (!is.na(ft)) sprintf(" (Fisher's exact test, p %s)", fmt_p(ft, eq = TRUE)) else ""
    if (pa - pp >= 0.2) s <- paste0(s, " Defended species were thus more common among the avoided species", pt, ", which is consistent with this defence reducing browsing.")
    else if (pp - pa >= 0.2) {
      ex <- zp$species[armed(zp[[col]])][1:min(3, ap)]
      s <- paste0(s, " Defended species were thus more common among the preferred species", pt, ": this defence did not prevent browsing (e.g. ", w_and(w_sp(ex)), ").")
    } else s <- paste0(s, " There was no clear difference between the groups", pt, ".")
    if (!is.na(ft) && ft >= 0.05 && abs(pp - pa) >= 0.2) s <- paste(s, "With so few species this difference is not statistically significant.")
    s
  }
  d1 <- defence("phys_def", "Physical defence", "spines, thorns or prickles")
  d2 <- defence("chem_def", "Chemical defence", "latex, resins, tannins or other chemical defences")
  s2 <- trimws(paste(d1, d2)); if (nzchar(s2)) out <- c(out, s2)
  # palatability from the literature vs observed preference
  pl <- tolower(trimws(m$palat)); hi <- pl %in% c("high", "very high"); lo <- pl %in% c("low", "unpalatable", "very low"); md <- pl %in% "medium"
  if (sum(hi | lo | md) >= 3) {
    s <- "Palatability reported in the literature compared with observed preference:"
    parts <- c(if (any(hi)) sprintf("species rated highly palatable had a mean D of %s (n = %d)", w_d(mean(m$D[hi])), sum(hi)),
               if (any(md)) sprintf("medium %s (n = %d)", w_d(mean(m$D[md])), sum(md)),
               if (any(lo)) sprintf("low or unpalatable %s (n = %d)", w_d(mean(m$D[lo])), sum(lo)))
    s <- paste(s, paste0(w_and(parts), "."))
    if (any(hi) && any(lo)) s <- paste(s, if (mean(m$D[hi]) > mean(m$D[lo])) "Overall, your results agree with the literature." else "Overall, your results do not follow the literature ratings, which is worth discussing (local conditions, browser community or season).")
    off <- m$species[(hi & m$D < -0.1) | (lo & m$D > 0.1)]
    if (length(off)) s <- paste(s, sprintf("Exceptions: %s.", w_and(sapply(off, function(x) { i <- which(m$species == x)[1]
      sprintf("%s (rated %s, D = %s)", w_sp(x), tolower(m$palat[i]), w_d(m$D[i])) }))))
    out <- c(out, s)
  }
  # leaf habit
  lh <- tolower(trimws(m$leaf_habit)); de <- grepl("^deciduous", lh); ev <- grepl("^evergreen", lh)
  if (sum(de) >= 2 && sum(ev) >= 2)
    out <- c(out, sprintf("Leaf habit: deciduous species had a mean D of %s (n = %d) and evergreen species %s (n = %d).", w_d(mean(m$D[de])), sum(de), w_d(mean(m$D[ev])), sum(ev)))
  refs <- unique(na.omit(trimws(unlist(strsplit(paste(na.omit(m$reference), collapse = ";"), ";")))))
  refs <- refs[nzchar(refs)]
  has_bib <- !is.null(bib) && nrow(bib) > 0
  out <- c(out, paste0("<span style='color:#5d6b58'>This interpretation links your results to the information you entered in the knowledge sheet; it is only as good as that sheet.",
                       if (length(refs) && has_bib) " Sources (from the sheet, completed from your Mendeley export) are listed below."
                       else if (length(refs)) paste0(" Sources listed there: ", htmltools::htmlEscape(paste(refs, collapse = "; ")), ". Load your Mendeley .bib export to get the full reference list.")
                       else " Add references to the sheet so that each statement can be cited.", "</span>"))
  if (length(refs) && has_bib) out <- c(out, bib_reflist(refs, bib))
  out
}


# ---- References from a BibTeX file: author-year matching and APA-like formatting ----
bib_people <- function(a) {          # "A. Eustace and D. Mathew Gunda" -> list of c(last, initials)
  if (is.na(a) || !nzchar(a)) return(list())
  lapply(trimws(strsplit(a, "\\s+and\\s+")[[1]]), function(p) {
    if (grepl(",", p)) { last <- trimws(sub(",.*", "", p)); first <- trimws(sub("^[^,]*,", "", p)) }
    else { w <- strsplit(p, "\\s+")[[1]]; k <- length(w)   # keep particles with the surname: "Sarie Van Belle" -> "Van Belle"
      while (k > 2 && tolower(w[k - 1]) %in% c("van", "von", "de", "der", "den", "da", "das", "dos", "del", "della", "di", "du", "le", "la", "ten", "ter", "bin", "ibn", "al")) k <- k - 1
      last <- paste(w[k:length(w)], collapse = " "); first <- paste(w[seq_len(k - 1)], collapse = " ") }
    tk <- strsplit(gsub("[.]", " ", first), "[\\s-]+", perl = TRUE)[[1]]; tk <- tk[nzchar(tk)]
    ini <- paste0(toupper(substr(tk, 1, 1)), collapse = ". ")
    c(last = last, ini = if (nzchar(ini)) paste0(ini, ".") else "")
  })
}
bib_format <- function(b) {          # one row of parse_bib() -> HTML reference
  ps <- bib_people(b$author)
  au <- vapply(ps, function(x) trimws(paste0(x[["last"]], ", ", x[["ini"]])), "")
  au <- if (length(au) == 0) "Anonymous" else if (length(au) == 1) au else if (length(au) <= 20) paste0(paste(au[-length(au)], collapse = ", "), ", & ", au[length(au)]) else paste0(paste(au[1:19], collapse = ", "), ", … ", au[length(au)])
  e <- function(x) htmltools::htmlEscape(x)
  ti <- ifelse(is.na(b$title), "Untitled", b$title); if (!grepl("[.?!]$", ti)) ti <- paste0(ti, ".")   # no "?." after a question
  pg <- if (!is.na(b$pages)) gsub("(\\d)\\s*-{1,2}\\s*(\\d)", "\\1\u2013\\2", b$pages) else NA_character_
  s <- paste0(e(au), " (", ifelse(is.na(b$year), "n.d.", b$year), "). ", e(ti))
  if (!is.na(b$journal)) {
    s <- paste0(s, " <i>", e(b$journal), "</i>")
    if (!is.na(b$volume)) s <- paste0(s, ", <i>", e(b$volume), "</i>")
    if (!is.na(b$issue)) s <- paste0(s, "(", e(b$issue), ")")
    if (!is.na(pg)) s <- paste0(s, ", ", e(pg))
    s <- paste0(s, ".")
  } else if (!is.na(b$booktitle)) s <- paste0(s, " In <i>", e(b$booktitle), "</i>", if (!is.na(pg)) paste0(" (pp. ", e(pg), ")") else "", ".")
  if (is.na(b$journal) && !is.na(b$publisher)) s <- paste0(s, " ", e(b$publisher), ".")
  if (!is.na(b$doi)) s <- paste0(s, " https://doi.org/", e(sub("^https?://(dx\\.)?doi\\.org/", "", b$doi)))
  else if (!is.na(b$url)) s <- paste0(s, " ", e(b$url))
  s
}
# match short citations ("Eustace 2018", "Eustace & Gunda 2018", "Eustace et al. 2018", or the BibTeX key) to the BibTeX rows
bib_match <- function(cites, bib) {
  ky <- tolower(bib$key)
  first_last <- vapply(seq_len(nrow(bib)), function(i) { p <- bib_people(bib$author[i]); if (length(p)) tolower(p[[1]][["last"]]) else "" }, "")
  lapply(cites, function(ct) {
    c0 <- trimws(ct); if (!nzchar(c0)) return(integer(0))
    i <- which(ky == tolower(gsub("\\s+", "", c0))); if (length(i)) return(i[1])
    yr <- regmatches(c0, regexpr("\\d{4}", c0)); nm <- tolower(trimws(sub("^([^,&(0-9]+?)(\\s+(et al\\.?|and|&).*)?[ ,(]*\\d{4}.*$", "\\1", c0)))
    nm <- sub("\\s+(et|and)$", "", nm)
    if (!length(yr)) return(integer(0))
    i <- which(bib$year == yr & (first_last == nm | endsWith(first_last, paste0(" ", nm)) | startsWith(nm, first_last) & nzchar(first_last)))
    if (length(i)) i[1] else integer(0)
  })
}
bib_reflist <- function(cites, bib) {   # -> paragraphs: heading, one per reference, and a note for missing ones
  cites <- unique(trimws(cites[nzchar(trimws(cites))]))
  if (!length(cites)) return(character(0))
  if (is.null(bib) || !nrow(bib)) return(character(0))
  m <- bib_match(cites, bib); hit <- unique(unlist(m)); miss <- cites[lengths(m) == 0]
  out <- character(0)
  if (length(hit)) {
    b <- bib[hit, , drop = FALSE]
    ord <- order(vapply(seq_len(nrow(b)), function(i) { p <- bib_people(b$author[i]); if (length(p)) tolower(p[[1]][["last"]]) else "zzz" }, ""), b$year)
    out <- c("<b>References</b>", vapply(ord, function(i) bib_format(b[i, , drop = FALSE]), ""))
  }
  if (length(miss)) out <- c(out, paste0("<span style='color:#9b2c2c'>Not found in your Mendeley export: ", htmltools::htmlEscape(paste(miss, collapse = "; ")),
                                         ". Check the spelling and year, or export these references from Mendeley too.</span>"))
  out
}
