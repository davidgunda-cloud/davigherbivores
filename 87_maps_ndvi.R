plugin <- list(
  id = "maps_ndvi", title = "Maps and NDVI", order = 87,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("Satellite greenness (Sentinel-2 NDVI) at every plot, from the Earth Engine script: is browsing heavier where the vegetation is greener or drier?",
        "Load the", tags$b("SITE_monthly_NDVI_per_point.csv"), "files, together with the browsing data (Availability sheet / utilization table)."),
      fluidRow(
        column(4, radioButtons(ns("view"), "Show",
                               c("Study area map (country and site)" = "study",
                                 "Map of the plots" = "map",
                                 "Browsing against NDVI, plot by plot" = "scatter",
                                 "NDVI month by month (fieldwork shaded)" = "monthly",
                                 "Sites: greenness and browsing" = "sites"))),
        column(4, uiOutput(ns("site_ui")),
                  uiOutput(ns("colour_ui")),
                  uiOutput(ns("study_ui")),
                  uiOutput(ns("species_ui"))),
        column(4, uiOutput(ns("link_ui")),
                  uiOutput(ns("period_ui")))),
      uiOutput(ns("figui")),
      fig_editor(ns),
      words_box(ns),
      tableOutput(ns("tab")),
      h4("Statistical test"),
      verbatimTextOutput(ns("test")),
      div(class = "dl", dl_buttons(ns), downloadButton(ns("dl_qgis"), "QGIS layer (CSV with lat / lon)")),
      p(class = "help-block", "The QGIS layer and the NDVI files contain the exact plot locations: keep them on your computer and never upload them to GitHub."))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    nd <- reactive({
      x <- data()$ndvi
      validate(need(nrow(x) > 0, "Load the NDVI files: SITE_monthly_NDVI_per_point.csv from the Earth Engine script (Google Drive, folder 'DaviGherbivores')."))
      x
    })
    b_all <- reactive(an_browse(data(), "avail"))
    b_site <- reactive({                                  # all browsing rows per site, with or without plot numbers
      x <- data()$avail; if (!nrow(x)) return(data.frame())
      data.frame(site = x$site, a = x$avail, u = x$browsed, stringsAsFactors = FALSE) })
    sites <- reactive(sort(unique(nd()$site)))

    output$site_ui <- renderUI({
      if (!input$view %in% c("map", "study")) return(NULL)
      s <- sites(); cur <- isolate(input$site)
      selectInput(session$ns("site"), "Site", s, selected = if (!is.null(cur) && cur %in% s) cur else s[1])
    })
    output$colour_ui <- renderUI({
      if (input$view != "map") return(NULL)
      mc <- ndvi_month_cols(nd()); lab <- format(month_date(mc), "%b %Y")
      cur <- isolate(input$colour)
      has_r <- !is.null(input$site) && input$site %in% data()$rasters$site
      ch <- c(if (has_r) c("Plots on the NDVI image (thesis map)" = "plain"), "Plot layout (transects, no image)" = "layout", "NDVI during fieldwork" = "ndvi", "% browsed (linked plots)" = "browse", setNames(mc, paste("NDVI in", lab)))
      tagList(
        selectInput(session$ns("colour"), "Colour the plots by", ch, selected = if (!is.null(cur) && cur %in% ch) cur else ch[1]),
        if (has_r) checkboxInput(session$ns("bg"), "Show the NDVI image (.tif) behind the plots", value = TRUE)
        else p(class = "help-block", "Tip: add SITE_NDVI_sampling.tif (Earth Engine script) to get a finished map with the satellite image behind the plots."),
        textInput(session$ns("credit"), "Map credit (bottom line)", value = "D. M. Gunda"),
        p(class = "help-block", "To download the map: open 'Edit and download this figure' below the map (PNG, TIFF or PDF, 300 dpi)."))
    })
    output$study_ui <- renderUI({
      if (input$view != "study") return(NULL)
      has_r <- !is.null(input$site) && input$site %in% data()$rasters$site
      tagList(
        radioButtons(session$ns("sa_scope"), "Show", c("The country and this site, side by side" = "one", "All study sites: Tanzania and Hungary" = "all"),
                     selected = if (is.null(isolate(input$sa_scope))) "one" else isolate(input$sa_scope)),
        radioButtons(session$ns("sa_right"), "Right-hand map (this site)", c(if (has_r) c("NDVI image with the plots" = "img"), "Plot layout (transects)" = "layout")),
        numericInput(session$ns("sa_lab"), "Label every n-th plot number (0 = no labels)", 0, min = 0, step = 5),
        p(class = "help-block", "To download: open 'Edit and download this figure' below the map. For two maps side by side, set the width to about 24 cm and the height to 13 cm."))
    })
    output$species_ui <- renderUI({
      if (!input$view %in% c("map", "scatter")) return(NULL)
      b <- b_all(); sp <- if (nrow(b)) sort(unique(b$species)) else character(0)
      cur <- isolate(input$species)
      selectInput(session$ns("species"), "Browsing of", c("All species", sp), selected = if (!is.null(cur) && cur %in% c("All species", sp)) cur else "All species")
    })
    output$link_ui <- renderUI({
      if (!input$view %in% c("map", "scatter")) return(NULL)
      s <- sites(); cur <- isolate(input$link)
      def <- if (!is.null(cur)) intersect(cur, s) else s[grepl("^valk", site_key(s))]
      checkboxGroupInput(session$ns("link"), "Link browsing to the GPS points at", s, selected = def)
    })
    output$period_ui <- renderUI({
      if (input$view != "monthly") return(NULL)
      g <- ndvi_guess_period(nd(), data())
      sv <- periods_load()                                               # what you typed last time wins
      for (s in names(sv)) if (s %in% names(g) || !length(g)) g[s] <- sv[[s]]
      cur <- isolate(input$period)
      tagList(
        textAreaInput(session$ns("period"), "Fieldwork period per site (shaded)",
                      value = if (!is.null(cur) && nzchar(cur)) cur else paste0(names(g), ": ", g, collapse = "\n"), rows = 4),
        p(class = "help-block", "One line per site, e.g. Valkó Forest: 2026-03 to 2026-07. Filled in from your data where possible; correct it if needed."))
    })
    # remember the fieldwork periods between sessions (a small text file in your R settings folder, not in the app folder)
    periods_file <- function() file.path(tools::R_user_dir("DaviGherbivores", "config"), "ndvi_fieldwork_periods.txt")
    periods_load <- function() {
      f <- periods_file(); if (!file.exists(f)) return(list())
      l <- tryCatch(readLines(f, encoding = "UTF-8", warn = FALSE), error = function(e) character(0)); l <- l[grepl(":", l)]
      setNames(as.list(trimws(sub("^[^:]*:", "", l))), trimws(sub(":.*$", "", l)))
    }
    period_typed <- debounce(reactive(input$period), 1500)
    observeEvent(period_typed(), {
      x <- period_typed(); if (is.null(x) || !nzchar(trimws(x))) return()
      old <- periods_load()
      l <- trimws(unlist(strsplit(x, "\n"))); l <- l[grepl(":", l)]
      for (s in l) { v <- trimws(sub("^[^:]*:", "", s)); if (nzchar(v)) old[[trimws(sub(":.*$", "", s))]] <- v }
      tryCatch({ dir.create(dirname(periods_file()), recursive = TRUE, showWarnings = FALSE)
                 writeLines(enc2utf8(paste0(names(old), ": ", unlist(old))), periods_file(), useBytes = TRUE) }, error = function(e) NULL)
    }, ignoreInit = TRUE)
    site_pts <- reactive({                               # one row per site: centre, country, number of plots
      x <- nd(); do.call(rbind, lapply(split(x, x$site), function(z)
        data.frame(site = z$site[1], lon = mean(z$lon), lat = mean(z$lat), plots = nrow(z), country = country_guess(z$site[1]), stringsAsFactors = FALSE)))
    })
    species <- reactive(if (is.null(input$species)) "All species" else input$species)

    pt <- reactive({
      link <- input$link
      validate(need(length(link) > 0, "Tick at least one site under 'Link browsing to the GPS points at' (top right)."))
      b <- b_all(); validate(need(nrow(b) > 0, "Load browsing data with plot numbers (Availability sheet / utilization table) to link it to NDVI."))
      p <- ndvi_plot_table(b, nd(), link, species())
      validate(need(nrow(p) > 0, "No plot number in the browsing data matches a GPS point ID at the ticked sites."))
      p
    })
    pt_or_empty <- reactive(tryCatch(pt(), error = function(e) data.frame()))
    b_used <- reactive({ b <- b_all(); if (!identical(species(), "All species")) b <- b[b$species %in% species(), , drop = FALSE]; b })

    map_df <- reactive({
      req(input$site, input$colour)
      z <- nd()[nd()$site == input$site, , drop = FALSE]
      p <- pt_or_empty()
      if (input$colour == "browse") {
        k <- plot_key(z$site, z$plot); i <- match(k, p$plot)
        z$value <- p$rate[i]; z$size <- p$a[i]
      } else z$value <- z[[if (input$colour %in% c("plain", "layout")) "ndvi" else input$colour]]
      z
    })
    colour_lab <- reactive(switch(input$colour, ndvi = , layout = , plain = "NDVI (fieldwork)", browse = "% browsed",
                                  paste("NDVI", format(month_date(input$colour), "%b %Y"))))

    tab <- reactive({
      switch(input$view,
        map = { z <- map_df()
          if (input$colour == "browse") data.frame(Site = z$site, Point = z$plot, Lat = round(z$lat, 6), Lon = round(z$lon, 6),
                                                   `NDVI (fieldwork)` = round(z$ndvi, 3), `Shoots available` = z$size, `% browsed` = pct_lab(z$value), check.names = FALSE)
          else data.frame(Site = z$site, Point = z$plot, Lat = round(z$lat, 6), Lon = round(z$lon, 6), setNames(list(round(z$value, 3)), colour_lab()), check.names = FALSE) },
        study = { st <- site_pts()
          data.frame(Site = st$site, Country = st$country, `Latitude (centre)` = round(st$lat, 4), `Longitude (centre)` = round(st$lon, 4),
                     `GPS plots` = st$plots, check.names = FALSE) },
        scatter = { p <- pt()
          data.frame(Site = p$site, Plot = p$plotid, `NDVI (fieldwork)` = round(p$ndvi, 3), Records = p$records,
                     Available = p$a, Browsed = p$u, `% browsed` = pct_lab(p$rate), check.names = FALSE) },
        monthly = { m <- ndvi_monthly(nd())
          data.frame(Site = m$site, Month = format(m$month, "%Y-%m"), Points = m$n, `Median NDVI` = round(m$med, 3),
                     `Lower quartile` = round(m$q1, 3), `Upper quartile` = round(m$q3, 3), check.names = FALSE) },
        sites = { s <- ndvi_site_table(nd(), b_site())
          data.frame(Site = s$site, `GPS points` = s$points, `Mean NDVI (fieldwork)` = round(s$ndvi, 3), SD = round(s$sd, 3),
                     `Shoots available` = s$a, Browsed = s$u, `% browsed` = pct_lab(s$rate),
                     `95% CI` = ifelse(is.na(s$a), "–", paste0(pct_lab(s$lo), " – ", pct_lab(s$hi))), check.names = FALSE) })
    })
    output$tab <- renderTable({
      t <- tab(); if (input$view == "map" && nrow(t) > 30) t <- head(t, 30)
      t[] <- lapply(t, function(v) if (is.numeric(v) && all(is.na(v) | v == round(v))) as.integer(v) else v); t
    }, digits = 3)

    ndvi_cols <- c("#8c510a", "#d8b365", "#f6e8c3", "#c7e9b4", "#5aae61", "#1b7837")
    fig <- reactive({
      switch(input$view,
        study = { st <- site_pts(); rs <- data()$rasters
          validate(need(requireNamespace("maps", quietly = TRUE), "The 'maps' package is needed: run Start_here.R again, or install.packages(\"maps\")."))
          two <- function(a, b) { validate(need(requireNamespace("patchwork", quietly = TRUE), "The 'patchwork' package is needed: run Start_here.R again, or install.packages(\"patchwork\")."))
                                  patchwork::wrap_plots(a, b, widths = c(1, 1.15)) + patchwork::plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") }
          if (identical(input$sa_scope, "all")) {
            cs <- unique(st$country[!is.na(st$country)]); validate(need(length(cs) > 0, "The country of the sites could not be recognised from their names."))
            maps_ <- lapply(cs, function(cc) country_map(cc, st))
            if (length(maps_) == 1) return(maps_[[1]])
            return(two(maps_[[1]], maps_[[2]]))
          }
          req(input$site); ss <- st[st$site == input$site, ]
          validate(need(nrow(ss) == 1 && isTRUE(!is.na(ss$country[1])), "The country of this site could not be recognised from its name."))
          left <- country_map(ss$country, st, highlight = input$site)
          z <- nd()[nd()$site == input$site, , drop = FALSE]; z$value <- NA
          right <- if (identical(input$sa_right, "img") && input$site %in% rs$site && requireNamespace("terra", quietly = TRUE))
                     ndvi_raster_map(z, rs$path[match(input$site, rs$site)], "plain", title = input$site, credit = if (is.null(input$credit)) "D. M. Gunda" else input$credit)
                   else layout_map(z, title = input$site, label_every = if (is.null(input$sa_lab) || is.na(input$sa_lab)) 0 else input$sa_lab)
          two(left, right) },
        map = { z <- map_df(); rs <- data()$rasters
          if (identical(input$colour, "layout")) return(layout_map(z, title = paste0(input$site, ": plot layout")))
          if (isTRUE(input$bg) && nrow(rs) && input$site %in% rs$site && requireNamespace("terra", quietly = TRUE)) {
            mode <- if (input$colour == "browse") "browse" else "plain"
            return(ndvi_raster_map(z, rs$path[match(input$site, rs$site)], mode,
                                   title = paste0(input$site, ": NDVI during fieldwork and survey plots"),
                                   credit = if (is.null(input$credit)) "" else input$credit))
          }
          lat0 <- mean(z$lat, na.rm = TRUE)
          xr <- range(z$lon, na.rm = TRUE); yr <- range(z$lat, na.rm = TRUE)
          pad <- max(diff(xr), diff(yr)) * 0.06 + 1e-4
          km <- nice_km(xr + c(-pad, pad), lat0); dlon <- km / (111.32 * cos(lat0 * pi / 180))
          x0 <- xr[1]; y0 <- yr[1] - pad * 0.6
          nas <- z[is.na(z$value), , drop = FALSE]; ok <- z[!is.na(z$value), , drop = FALSE]
          g <- ggplot() +
            geom_point(data = nas, aes(x = lon, y = lat), shape = 21, colour = "#9aa394", fill = "white", size = 1.8)
          if (input$colour == "browse") {
            g <- g + geom_point(data = ok, aes(x = lon, y = lat, fill = value, size = size), shape = 21, colour = "#3a3a3a", stroke = 0.3) +
              scale_fill_gradientn(colours = c("#fff7e6", "#f2c46d", DG_OCHRE, "#7f2704"), labels = pct_axis, limits = c(0, 1), name = colour_lab()) +
              scale_size_area(max_size = 6, name = "Shoots available")
          } else {
            g <- g + geom_point(data = ok, aes(x = lon, y = lat, fill = value), shape = 21, colour = "#3a3a3a", stroke = 0.25, size = 2.6) +
              scale_fill_gradientn(colours = ndvi_cols, name = colour_lab())
          }
          g + annotate("segment", x = x0, xend = x0 + dlon, y = y0, yend = y0, linewidth = 1.2) +
            annotate("text", x = x0 + dlon / 2, y = y0, label = paste(if (km < 1) paste(km * 1000, "m") else paste(km, "km")), vjust = -0.6, size = 3.3) +
            annotate("text", x = xr[2] + pad * 0.5, y = yr[2] + pad * 0.3, label = "N\n↑", size = 4, fontface = "bold", lineheight = 0.8) +
            coord_quickmap(xlim = xr + c(-pad, pad), ylim = c(y0 - pad * 0.4, yr[2] + pad)) +
            labs(x = "Longitude (°)", y = "Latitude (°)", title = input$site) + theme_dg() },
        scatter = { p <- pt(); ms <- length(unique(p$site)) > 1
          g <- ggplot(p, aes(x = ndvi, y = rate)) +
            geom_smooth(aes(weight = a), method = "glm", method.args = list(family = quasibinomial), formula = y ~ x,
                        colour = DG_GREEN, fill = "#cfdcc8", se = TRUE)
          g + (if (ms) geom_point(aes(size = a, colour = site), alpha = 0.8) else geom_point(aes(size = a), colour = DG_OCHRE, alpha = 0.8)) +
            scale_size_area(max_size = 7, name = "Shoots available") +
            scale_y_continuous(labels = pct_axis, limits = c(0, 1)) +
            labs(x = "NDVI at the plot during fieldwork (Sentinel-2, 15 m radius)", y = "% browsed in the plot", colour = "Site") + theme_dg() },
        monthly = { m <- ndvi_monthly(nd()); m <- m[!is.na(m$med), ]
          pr <- parse_periods(input$period); pr <- pr[pr$site %in% m$site, , drop = FALSE]
          g <- ggplot(m, aes(x = month, y = med, colour = site, fill = site))
          if (nrow(pr)) g <- g + geom_rect(data = pr, aes(xmin = start, xmax = end, ymin = -Inf, ymax = Inf, fill = site), inherit.aes = FALSE, alpha = 0.15, colour = NA)
          g + geom_ribbon(aes(ymin = q1, ymax = q3), alpha = 0.2, colour = NA) + geom_line(linewidth = 1) + geom_point(size = 1.6) +
            scale_x_date(date_breaks = "3 months", date_labels = "%b\n%Y") +
            labs(x = NULL, y = "NDVI (median of the plots, band = quartiles)", colour = "Site", fill = "Site") +
            theme_dg() + theme(legend.position = "bottom") },
        sites = { s <- ndvi_site_table(nd(), b_site()); s <- s[!is.na(s$rate), ]
          validate(need(nrow(s) > 0, "Load the browsing data (Availability sheet / utilization table) for the same sites."))
          ggplot(s, aes(x = ndvi, y = rate)) +
            geom_segment(aes(x = ndvi - sd, xend = ndvi + sd, y = rate, yend = rate), colour = "#9aa394", na.rm = TRUE) +
            geom_pointrange(aes(ymin = lo, ymax = hi), colour = DG_OCHRE, size = 0.7) +
            geom_text(aes(label = site), hjust = -0.12, vjust = -0.7, size = 3.6) +
            scale_y_continuous(labels = pct_axis, limits = c(0, NA), expand = expansion(mult = c(0, 0.15))) +
            scale_x_continuous(expand = expansion(mult = c(0.15, 0.3))) +
            labs(x = "Mean NDVI during fieldwork (± SD across plots)", y = "% of shoots browsed (95% CI)") + theme_dg() })
    })
    output$figui <- renderUI(plotOutput(session$ns("fig"), height = if (input$view %in% c("map", "study")) "580px" else "440px"))

    output$test <- renderPrint({
      if (input$view == "scatter") {
        t <- ndvi_test(b_used(), pt())
        if (is.null(t)) return(cat("Not enough plots (at least 4) or no variation in NDVI.\n"))
        cmp_print(paste0("Browsing changes with NDVI (per 0.1 NDVI", if (t$multi) ", site included" else "", ")"), t$lrt)
        cat("Odds ratio per 0.1 NDVI (binomial GLM): ", round(t$or, 2), "\n", sep = "")
        cat("Spearman correlation across ", t$n, " plots: rho = ", round(t$rho, 2), ", p ", fmt_p(t$rho_p, eq = TRUE), "\n", sep = "")
      } else if (input$view == "sites") {
        cat("With only a few sites there is no test here: compare the sites descriptively, and use the plot-by-plot view for a test.\n")
      } else cat("No test for this view.\n")
    })

    words <- reactive({
      esc <- function(v) htmltools::htmlEscape(v); out <- character(0)
      if (input$view %in% c("map", "monthly", "sites")) {
        s <- ndvi_site_table(nd(), b_site())
        out <- c(out, paste0("Mean NDVI during fieldwork was ", w_and(sprintf("%.2f at %s (SD %.2f, %d plots)", s$ndvi, esc(s$site), s$sd, s$points)), "."))
        sb <- s[!is.na(s$rate), ]
        if (nrow(sb) > 1) {
          same <- stats::cor(sb$ndvi, sb$rate) > 0
          out <- c(out, sprintf("The share of shoots browsed was %s. %s", w_and(sprintf("%s at %s", pct_lab(sb$rate), esc(sb$site))),
                                if (same) "Browsing was higher at the greener site(s)." else "Browsing was higher at the less green site(s)."),
                   "<span style='color:#5d6b58'>With so few sites, greenness and the many other differences between them (animals, plants, season) can't be separated; read this as a description, not a test.</span>")
        }
      }
      if (input$view == "study") {
        st <- site_pts(); dd <- function(v, pos, neg) sprintf("%.2f°%s", abs(v), ifelse(v >= 0, pos, neg))
        out <- c(out, paste0("Study sites: ", w_and(sprintf("%s (%s; %s, %s; %d plots)", esc(st$site), esc(st$country), dd(st$lat, "N", "S"), dd(st$lon, "E", "W"), st$plots)), "."),
                 "<span style='color:#5d6b58'>Country outlines, lakes and capitals: Natural Earth / CIA World Data Bank via the R 'maps' package; small boundary details may be simplified.</span>")
      }
      if (input$view == "monthly") {
        m <- ndvi_monthly(nd()); m <- m[!is.na(m$med), ]
        for (s in unique(m$site)) { z <- m[m$site == s, ]
          out <- c(out, sprintf("At %s the median NDVI ranged from %.2f (%s) to %.2f (%s).", esc(s), min(z$med), format(z$month[which.min(z$med)], "%B %Y"),
                                max(z$med), format(z$month[which.max(z$med)], "%B %Y"))) }
      }
      if (input$view %in% c("scatter", "map") && nrow(pt_or_empty())) {
        p <- pt(); t <- ndvi_test(b_used(), p)
        what <- if (identical(species(), "All species")) "shoots" else paste0("shoots of ", w_sp(species()))
        s <- sprintf("Browsing could be linked to NDVI at %d plots (%s).", nrow(p), w_and(esc(unique(p$site))))
        if (!is.null(t)) { st <- cmp_stat(t$lrt)
          if (!is.null(st)) s <- paste(s, if (st$p < 0.05)
            sprintf("The proportion of %s browsed %s significantly with greenness (%s); each 0.1 increase in NDVI multiplied the odds of a shoot being browsed by %.2f (Spearman's ρ across plots = %.2f).",
                    what, if (t$or > 1) "increased" else "decreased", st$txt, t$or, t$rho)
            else sprintf("The proportion of %s browsed was not significantly related to NDVI at the plot (%s; Spearman's ρ = %.2f).", what, st$txt, t$rho)) }
        if (stats::sd(p$ndvi) < 0.03) s <- paste(s, sprintf("NDVI varied little between these plots (SD %.3f), so this test has little power to detect an effect of greenness.", stats::sd(p$ndvi)))
        out <- c(out, s)
      }
      if (input$view %in% c("scatter", "map"))
        out <- c(out, "<span style='color:#5d6b58'>NDVI is averaged within 15 m of each plot centre from cloud-free Sentinel-2 images (10 m pixels); a plot with trees above a sparse understorey can look green while the browse layer is dry. Only sites whose plot numbers are the GPS point numbers are linked.</span>")
      out
    })
    render_words(output, "maps_ndvi", words)
    register_downloads(output, "maps_ndvi", tab, fig, 8, 6, input = input)
    output$dl_qgis <- downloadHandler(filename = function() paste0("DaviGherbivores_QGIS_points_", Sys.Date(), ".csv"),
                                      content = function(f) readr::write_csv(ndvi_qgis(nd(), pt_or_empty()), f, na = ""))
  })
)
