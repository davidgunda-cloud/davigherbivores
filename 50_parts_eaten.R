plugin <- list(
  id = "parts", title = "Parts eaten", order = 50,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("Which plant parts were eaten, from browsed plants (Export CSV) and browsed height classes (Availability sheet)."),
      plotOutput(ns("fig"), height = "380px"),
      fig_editor(ns),
      words_box(ns),
      tableOutput(ns("tab")),
      dl_buttons(ns))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    tab <- reactive({
      d <- data(); rows <- list()
      if (nrow(d$plants)) {
        b <- d$plants[d$plants$used & !is.na(d$plants$parts), , drop = FALSE]
        if (nrow(b)) rows$p <- data.frame(source = "Browsed plants", part = split_parts(b$parts), base = nrow(b))
      }
      if (nrow(d$avail)) {
        b <- d$avail[d$avail$browsed > 0 & !is.na(d$avail$part), , drop = FALSE]
        if (nrow(b)) rows$a <- data.frame(source = "Browsed height classes", part = split_parts(b$part), base = nrow(b))
      }
      validate(need(length(rows) > 0, "No parts eaten recorded yet. They come from browsed plants or browsed height classes."))
      bind_rows(rows) %>% group_by(source, part) %>%
        summarise(records = n(), base = first(base), .groups = "drop") %>%
        mutate(share = records / base) %>% arrange(source, desc(share))
    })
    fig <- reactive({
      ggplot(tab(), aes(x = reorder(part, share), y = share, fill = source)) +
        geom_col(position = "dodge") + coord_flip() +
        scale_y_continuous(labels = pct_axis) +
        scale_fill_manual(values = c(DG_OCHRE, DG_GREEN)) +
        labs(x = NULL, y = "Share of browsed records with this part eaten", fill = NULL) +
        theme_dg() + theme(legend.position = "bottom")
    })
    # output$fig is drawn by register_downloads() (applies the "Edit figure" settings)
    output$tab <- renderTable({
      t <- tab()
      data.frame(Data = t$source, Part = t$part, Records = t$records, `Share of browsed records` = pct_lab(t$share), check.names = FALSE)
    })
    # ---- Results in words ----
    words <- reactive({
      t <- tab(); out <- character(0)
      for (src in unique(t$source)) {
        z <- t[t$source == src, ] %>% arrange(desc(share)); base <- z$base[1]
        what <- if (src == "Browsed plants") sprintf("Of %s browsed plants with parts recorded,", w_num(base)) else sprintf("Of %s browsed height-class records with parts recorded,", w_num(base))
        items <- paste0(htmltools::htmlEscape(tolower(z$part)), " in ", pct_lab(z$share))
        items[1] <- paste0(htmltools::htmlEscape(tolower(z$part[1])), " were eaten in ", pct_lab(z$share[1]), " of them")
        s <- sprintf("%s %s.", what, w_and(items))
        out <- c(out, s)
      }
      if (length(out)) out <- c(out, "<span style='color:#5d6b58'>Shares can add up to more than 100%, because several parts can be eaten from the same plant.</span>")
      out
    })
    render_words(output, "parts_eaten", words)
    register_downloads(output, "parts_eaten", tab, fig, 8, 5, input = input)
  })
)
