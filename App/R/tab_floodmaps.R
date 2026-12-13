floodmaps_ui <- function() {
  nav_panel(
    "Flood maps", value = "floodmaps",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 290,
        radioButtons("fm_scen", "DEP stormwater scenario", scenarios, "map_extreme_2080"),
        checkboxInput("fm_rain_only", "Rain-driven sites only", FALSE),
        sliderInput("fm_opacity", "Flood map opacity", 0.2, 1, 1, step = 0.1, ticks = FALSE),
        p(class = "small text-muted",
          "DEP modeled where a design storm floods streets: Limited is 1.77 in/hr, Moderate 2.13 in/hr (current and 2050 sea level), Extreme 3.66 in/hr with 2080 sea level. ",
          "Light blue is nuisance flooding (4 in to 1 ft), dark blue deep and contiguous flooding (over 1 ft). Orange, shown only in the 2050 and 2080 scenarios, is where DEP expects regular high tides to reach with sea level rise, without any storm. Each sensor takes the worst storm class within its footprint. ",
          "The DEP layer draws at zoom 12 and closer; zoom out to see every sensor.")
      ),
      layout_columns(
        col_widths = c(7, 5),
        card(full_screen = TRUE,
             card_header("Sensors on DEP's modeled flood map, colored by observed flood rate"),
             leafletOutput("fm_map", height = "620px")),
        div(
          card(card_header(textOutput("fm_title", inline = TRUE)), plotlyOutput("fm_bars", height = "300px")),
          card(card_header("Sites by map class and observed flood rate"), DTOutput("fm_table"))
        )
      )
    )
  )
}

floodmaps_server <- function(input, output, session, goto_site) {
  fm <- reactive({
    s <- if (input$fm_rain_only) filter(sites, !tidal) else sites
    s |> mutate(cls = factor(as.character(.data[[input$fm_scen]]), names(map_col))) |> filter(!is.na(cls))
  })
  output$fm_map <- renderLeaflet({
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      basemap() |>
      setView(-73.88, 40.68, 12) |>
      addLegend("bottomright", colors = unname(rate_col), labels = names(rate_col), title = "Events per<br>sensor-year", opacity = 0.9) |>
      addLegend("bottomleft", colors = unname(dep_tile_col), labels = c("Nuisance (4 in to 1 ft)", "Deep (over 1 ft)", "Future high tides (2050, 2080)"), title = "DEP flood map", opacity = 0.9)
  })
  observe({
    req(input$fm_map_zoom)
    leafletProxy("fm_map") |> clearGroup("dep") |>
      addTiles(tile_url(scenario_tiles[[input$fm_scen]]), group = "dep",
               options = tileOptions(opacity = input$fm_opacity, minNativeZoom = 13, maxNativeZoom = 16, minZoom = 12, maxZoom = 19, zIndex = 300),
               attribution = "NYC DEP Stormwater Flood Maps")
  })
  observe({
    req(input$fm_map_zoom)
    s <- fm() |> arrange(events_per_year)
    leafletProxy("fm_map") |> clearGroup("sites") |>
      addCircleMarkers(data = s, lng = ~lon, lat = ~lat, radius = ~4 + 1.5 * sqrt(events_per_year), group = "sites", layerId = ~paste0("fm", site_id),
                       color = "black", weight = 1, fillColor = ~unname(rate_col[as.character(rate)]), fillOpacity = 0.95,
                       label = ~paste0(site, ": ", num(events_per_year, 1), " per sensor-year, map says ", cls))
  })
  observeEvent(input$fm_map_marker_click, goto_site(sub("^fm", "", input$fm_map_marker_click$id)))

  agree <- reactive(fm() |> summarize(n = n(), flooded = mean(events > 0), rate = median(events_per_year), .by = cls) |> arrange(cls))
  output$fm_title <- renderText({
    a <- agree()
    f <- setNames(a$flooded, a$cls)
    paste0("Where the map shows deep flooding, ", pct(f["deep"]), " of sensors have flooded; where it shows none, ", pct(f["none"]), " still have")
  })
  output$fm_bars <- renderPlotly({
    a <- agree()
    plot_ly(a, x = ~cls, y = ~flooded, type = "bar", marker = list(color = unname(map_col[as.character(a$cls)]), line = list(color = "#555555", width = 1)),
            hoverinfo = "text", text = ~paste0(cls, ": ", n, " sites, ", pct(flooded), " flooded at least once, median ", num(rate, 2), " events per sensor-year"),
            textposition = "none") |>
      add_text(x = ~cls, y = ~flooded, text = ~paste0(pct(flooded), " of ", n), textposition = "top center", hoverinfo = "skip", textfont = list(size = 12), inherit = FALSE) |>
      layout(xaxis = list(title = "DEP map class at the sensor"), yaxis = list(title = "Sites that flooded", tickformat = ".0%", range = c(0, 1.1))) |>
      pcfg(legend = FALSE)
  })
  output$fm_table <- renderDT({
    d <- fm()
    t <- cbind(`Map class` = levels(d$cls), as.data.frame.matrix(table(d$cls, d$rate)))
    datatable(t, rownames = FALSE, selection = "none", class = "compact", options = list(dom = "t", ordering = FALSE))
  })
}
