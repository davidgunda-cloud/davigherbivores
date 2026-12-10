plugin <- list(
  id = "overview", title = "Overview", order = 0,
  ui = function(id) {
    ns <- NS(id)
    tagList(
      p("What is loaded, after the site and season filters on the left."),
      tableOutput(ns("tab")),
      plotOutput(ns("fig"), height = "340px"),
      fig_editor(ns),
      dl_buttons(ns))
  },
  server = function(id, data) moduleServer(id, function(input, output, session) {
    tab <- reactive({
      d <- data()
      parts <- list(
        "Plant records" = d$plants, "Availability rows" = d$avail,
        "Phenology observations" = d$phen, "Animal signs" = d$signs,
        "Lab measurements" = d$lab, "Morphology measurements" = d$morph,
        "Camera-trap rows" = d$cams, "NDVI points (satellite)" = d$ndvi)
      rows <- lapply(names(parts), function(k) {
        x <- parts[[k]]
        if (is.null(x) || !nrow(x)) return(NULL)
        if (!"site" %in% names(x)) x$site <- NA
        if (!"season" %in% names(x)) x$season <- if (k == "NDVI points (satellite)") "Satellite (all months)" else NA
        x %>% mutate(site = ifelse(is.na(site), "Site not given", as.character(site)),
                     season = ifelse(is.na(season), "Season not given", as.character(season))) %>%
          count(site, season, name = "records") %>% mutate(type = k)
      })
      rows <- bind_rows(rows)
      if (!nrow(rows)) return(data.frame())
      rows %>% select(type, site, season, records)
    })
    fig <- reactive({
      t <- tab()
      validate(need(nrow(t) > 0, "Add data files on the left to start."))
      ggplot(t, aes(x = site, y = records, fill = type)) +
        geom_col(position = position_dodge2(preserve = "single", padding = 0.2), width = 0.5) + facet_wrap(~season) +
        scale_fill_manual(values = c(DG_GREEN, DG_OCHRE, "#7c3aed", "#5d6b58", "#0f766e", "#be185d", "#b45309", "#1b7837")) +
        labs(x = NULL, y = "Records", fill = NULL) + theme_dg() +
        theme(axis.text.x = element_text(angle = 20, hjust = 1), legend.position = "bottom")
    })
    output$tab <- renderTable({
      t <- tab()
      req(nrow(t) > 0)
      setNames(t, c("Data", "Site", "Season", "Records"))
    })
    # output$fig is drawn by register_downloads() (applies the "Edit figure" settings)
    register_downloads(output, "overview", tab, fig, input = input)
  })
)
