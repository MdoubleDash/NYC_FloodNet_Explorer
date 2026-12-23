storm_surge <- c("At the hour the water peaked" = "surge_ft", "Largest in the flood window" = "surge_max_ft")

storms_ui <- function() {
  nav_panel(
    "Storms", value = "storms",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 330,
        selectizeInput("storm", "Storm day", storm_choices, selected = as.character(ida)),
        sliderInput("storm_hour", "Hour (drag or press play)", min = 0, max = 48, value = 0, step = 1, ticks = FALSE,
                    animate = animationOptions(interval = 500)),
        div(class = "fw-semibold mb-2", textOutput("storm_clock")),
        radioButtons("storm_surge", "Surge measure", storm_surge),
        uiOutput("storm_summary"),
        p(class = "small text-muted", "ARI (average recurrence interval) is how many years pass, on average, between rains this heavy at a spot. ",
          "Surge is how far the water at the NOAA gauges rose above the predicted tide, with the slow rise in sea level removed. It measures the coastal storm at the gauge, which can be far from a given sensor.")
      ),
      layout_columns(
        col_widths = c(7, 5),
        card(full_screen = TRUE,
             card_header(textOutput("storm_title", inline = TRUE)),
             leafletOutput("storm_map", height = "640px"),
             card_footer(class = "small text-muted", "Blue squares: radar rain in that hour (squares about 1 km wide). Red circles: sensors flooding in that hour, bigger for deeper water. Gray dots: other deployed sensors.")),
        div(
          card(card_header("Citywide rain and flooded sensors, hour by hour"), plotlyOutput("storm_rain", height = "230px")),
          card(card_header(textOutput("storm_tide_title", inline = TRUE)), plotlyOutput("storm_tide", height = "260px")),
          card(card_header(textOutput("storm_wind_title", inline = TRUE)), plotlyOutput("storm_wind", height = "170px"))
        )
      )
    )
  )
}

# Highest flood ARI on a storm day, with the rain duration that set it
top_ari <- function(d) {
  e <- events[events$date == d & !is.na(events$ari), ]
  if (!nrow(e)) return("n/a")
  e <- e[which.max(e$ari), ]
  paste0(if (e$ari < 1) "under 1" else format(round(e$ari), big.mark = ","), " yr (", e$ari_hours, " hr)")
}

storms_server <- function(input, output, session) {
  storm <- reactive({ req(input$storm); as.Date(input$storm) })
  win <- reactive(storm_window(storm()))
  st_ev <- reactive({
    w <- win()
    events[events$hour_b >= w[1] & events$hour_a <= w[49], ]
  })
  flooding <- reactive({
    w <- win()
    vapply(w, \(i) sum(st_ev()$hour_a <= i & st_ev()$hour_b >= i), 0L)
  })
  city <- reactive(rain_city[match(win(), rain_city$i), ])

  observeEvent(storm(), {
    peak <- which.max(coalesce(city()$rain_city_in, 0)) - 1
    updateSliderInput(session, "storm_hour", value = peak)
  })
  hour_raw <- reactive(win()[min(max(input$storm_hour, 0), 48) + 1])
  hour <- debounce(hour_raw, 150)

  output$storm_clock <- renderText({
    i <- hour_raw()
    r <- rain_city$rain_city_in[rain_city$i == i]
    paste0("Hour ending ", fdt(hour_time(i)), ": ", if (length(r) && !is.na(r)) paste(num(r, 2), "in citywide") else "radar missing")
  })

  output$storm_title <- renderText({
    ci <- city(); d <- storm()
    tot <- sum(ci$rain_city_in, na.rm = TRUE)
    k <- which.max(coalesce(ci$rain_city_in, 0))
    n <- length(unique(st_ev()$sensor_id))
    end <- hour_time(ci$i[k]); h <- as.integer(format(c(end - 3600, end), "%H"))
    h12 <- ifelse(h %% 12 == 0, 12, h %% 12); ap <- ifelse(h < 12, "AM", "PM")
    when <- if (ap[1] == ap[2]) paste0(h12[1], " to ", h12[2], " ", ap[2]) else paste0(h12[1], " ", ap[1], " to ", h12[2], " ", ap[2])
    paste0(fd(d), ": ", num(tot, 1), " inches of rain citywide over 48 hours, peaking at ", num(ci$rain_city_in[k], 2), " inches from ", when,
           " and ", if (n == 0) "no sensors" else if (n == 1) "1 sensor" else paste(n, "sensors"), " recorded flooding")
  })

  output$storm_summary <- renderUI({
    d <- storm(); r <- storm_days[storm_days$date == d, ]; e <- st_ev()
    sv <- input$storm_surge
    g <- storm_list[[as.character(d)]]
    cell_tot <- if (!is.null(g)) max(rowsum(g$rain_in, as.integer(g$grid))) else NA
    act <- active_on(d)
    tags$table(class = "table table-sm small",
               tags$tbody(
                 tags$tr(tags$td("Sensors deployed"), tags$td(act)),
                 tags$tr(tags$td("Flooded that day"), tags$td(if (nrow(r)) paste0(r$sensors, " (", pct(r$sensors / act), ")") else 0)),
                 tags$tr(tags$td("Floods in these 48 hours"), tags$td(paste0(nrow(e), " (", sum(e$tidal), " tidal, ", sum(!e$tidal), " stormwater)"))),
                 tags$tr(tags$td("Wettest grid cell, 48 h"), tags$td(paste(num(cell_tot, 2), "in"))),
                 tags$tr(tags$td("Highest ARI"), tags$td(top_ari(d))),
                 tags$tr(tags$td(if (sv == "surge_ft") "Gauge surge at peak water" else "Largest gauge surge"),
                         tags$td(if (nrow(r) && !is.na(r[[sv]])) paste(num(r[[sv]], 2), "ft") else "n/a")),
                 tags$tr(tags$td("Max wind, JFK or LGA"), tags$td(if (nrow(r)) paste0(num(r$wind_max_mph, 0), " mph, gusts ", num(r$gust_max_mph, 0)) else "n/a"))
               ))
  })

  output$storm_map <- renderLeaflet({
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      basemap() |>
      setView(-73.93, 40.70, 10) |>
      addLegend("bottomright", colors = rain_pal(head(rain_bins, -1) + 0.001), opacity = 0.8, title = "Rain (in/hr)",
                labels = paste0(head(rain_bins, -1), " to ", rain_bins[-1]))
  })
  observe({
    req(input$storm_map_zoom)
    d <- storm()
    s <- sensors[sensors$installed <= d & (is.na(sensors$removed) | sensors$removed > d), ]
    leafletProxy("storm_map") |> clearGroup("active") |>
      addCircleMarkers(data = s, lng = ~lon, lat = ~lat, radius = 2.5, group = "active", stroke = FALSE,
                       fillColor = "#666666", fillOpacity = 0.6, label = ~sensor)
  })
  observe({
    req(input$storm_map_zoom)
    i <- hour()
    g <- storm_list[[as.character(storm())]]
    g <- g[g$i == i & g$rain_in >= 0.01, ]
    xy <- grid_cells[as.integer(g$grid), ]
    fl <- st_ev()[st_ev()$hour_a <= i & st_ev()$hour_b >= i, ]
    sv <- input$storm_surge
    p <- leafletProxy("storm_map") |> clearGroup("rain") |> clearGroup("flood")
    if (nrow(g)) p <- addRectangles(p, lng1 = xy$lon - 0.005, lat1 = xy$lat - 0.005, lng2 = xy$lon + 0.005, lat2 = xy$lat + 0.005,
                                    group = "rain", stroke = FALSE, fillColor = rain_pal(g$rain_in), fillOpacity = 0.65)
    if (nrow(fl)) {
      fl <- left_join(fl, select(sensors, sensor_id, lat, lon), by = "sensor_id") |> mutate(surge_sel = .data[[sv]])
      addCircleMarkers(p, data = fl, lng = ~lon, lat = ~lat, radius = ~5 + pmin(depth_in, 24) / 3, group = "flood",
                       color = "black", weight = 1.5, fillColor = oi[["vermillion"]], fillOpacity = 0.9,
                       label = ~paste0(site, " (", tolower(type), "): ", num(depth_in, 1), " in"),
                       popup = ~paste0("<b>", site, "</b><br>", fdt(start), " to ", ifelse(format(start, "%F") == format(end, "%F"), format(end, "%H:%M"), fdt(end)),
                                       "<br>Max depth ", num(depth_in, 1), " in, ", num(duration_min), " min",
                                       "<br>Peak 1 h rain ", num(rain_1h, 2), " in (ARI ", num(ari, 2), " yr)",
                                       "<br>Surge at the NOAA gauge (", tolower(names(storm_surge)[storm_surge == sv]), "): ", num(surge_sel, 2), " ft"))
    }
  })

  output$storm_rain <- renderPlotly({
    ci <- city(); x <- pfmt(hour_time(ci$i))
    up <- plot_ly(x = x, y = ci$rain_city_in, type = "bar", name = "Citywide mean", marker = list(color = oi[["blue"]]), textposition = "none",
                  hoverinfo = "text", text = paste0(fdt(hour_time(ci$i)), "<br>Citywide ", num(ci$rain_city_in, 2), " in")) |>
      add_lines(x = x, y = ci$rain_city_max_in, name = "Wettest grid cell", line = list(color = oi[["sky"]], width = 2), inherit = FALSE,
                hoverinfo = "text", text = paste0("Wettest grid cell ", num(ci$rain_city_max_in, 2), " in")) |>
      layout(yaxis = list(title = "in/hr"))
    lo <- plot_ly(x = x, y = flooding(), type = "scatter", mode = "lines", name = "Sensors flooding", fill = "tozeroy",
                  line = list(color = oi[["vermillion"]], shape = "hv"), fillcolor = paste0(oi[["vermillion"]], "40"),
                  hoverinfo = "text", text = paste(flooding(), "sensors flooding")) |>
      layout(yaxis = list(title = "Sensors"))
    subplot(up, lo, nrows = 2, shareX = TRUE, heights = c(0.6, 0.4), titleY = TRUE, margin = 0.04) |>
      layout(xaxis = date_ax(), shapes = list(vline(pfmt(hour_time(isolate(hour_raw())))))) |>
      pcfg()
  })

  tide_win <- reactive({
    w <- win()
    tide$hourly[tide$hourly$i >= w[1] & tide$hourly$i <= w[49], ] |> mutate(name = tide_short[gauge], x = pfmt(hour_time(i)))
  })
  output$storm_tide_title <- renderText({
    t <- tide_win() |> filter(!is.na(surge_ft))
    if (!nrow(t)) return("No tide data for this window")
    sv <- input$storm_surge
    s <- t |> summarize(at_peak = surge_ft[which.max(level_ft)], top = max(surge_ft), .by = name)
    k <- which.max(if (sv == "surge_ft") s$at_peak else s$top)
    paste0(if (sv == "surge_ft") "Surge when the water peaked: " else "Largest surge: ",
           num(if (sv == "surge_ft") s$at_peak[k] else s$top[k], 2), " ft at ", s$name[k])
  })
  output$storm_tide <- renderPlotly({
    t <- tide_win(); req(nrow(t) > 0)
    sv <- input$storm_surge
    noaa <- t |> filter(!is.na(surge_ft))
    pts <- noaa |> slice(if (sv == "surge_ft") which.max(level_ft) else which.max(surge_ft), .by = name)
    gcol <- setNames(unname(oi[c("blue", "green", "purple", "orange", "sky", "gray")]), tide_short)
    up <- plot_ly(); lo <- plot_ly()
    for (g in unique(t$name)) {
      tg <- t[t$name == g, ]; ng <- noaa[noaa$name == g, ]
      up <- add_lines(up, data = tg, x = ~x, y = ~level_ft, name = g, legendgroup = g, line = list(color = gcol[[g]], width = 1.5),
                      hoverinfo = "text", text = ~paste0(name, "<br>", fdt(hour_time(i)), ": ", num(level_ft, 2), " ft"))
      if (nrow(ng)) lo <- add_lines(lo, data = ng, x = ~x, y = ~surge_ft, name = g, legendgroup = g, showlegend = FALSE, line = list(color = gcol[[g]], width = 1.5),
                                    hoverinfo = "text", text = ~paste0(name, " surge ", num(surge_ft, 2), " ft"))
    }
    if (nrow(pts)) lo <- add_markers(lo, data = pts, x = ~x, y = ~surge_ft, showlegend = FALSE, hoverinfo = "text", text = ~paste0(name, ": ", num(surge_ft, 2), " ft"),
                                     marker = list(size = 10, color = unname(gcol[pts$name]), line = list(color = "black", width = 1)))
    up <- layout(up, yaxis = list(title = "Level (ft)")); lo <- layout(lo, yaxis = list(title = "Surge (ft)"))
    subplot(up, lo, nrows = 2, shareX = TRUE, titleY = TRUE, margin = 0.04) |>
      layout(xaxis = date_ax(), shapes = list(vline(pfmt(hour_time(isolate(hour_raw()))))),
             margin = list(t = 40)) |>
      pcfg(legend = list(orientation = "h", x = 0, y = 1.02, yanchor = "bottom", font = list(size = 10)))
  })

  wind_win <- reactive({
    w <- win()
    airport_h[airport_h$i >= w[1] & airport_h$i <= w[49], ] |> mutate(station = as.character(station), x = pfmt(hour_time(i)))
  })
  output$storm_wind_title <- renderText({
    a <- wind_win() |> filter(!is.na(wind_mph))
    if (!nrow(a)) return("No airport wind for this window")
    k <- which.max(a$wind_mph)
    paste0("Strongest sustained wind: ", num(a$wind_mph[k], 0), " mph at ", a$station[k], ", ", fdt(hour_time(a$i[k])))
  })
  output$storm_wind <- renderPlotly({
    a <- wind_win(); req(nrow(a) > 0)
    wcol <- c(EWR = oi[["vermillion"]], JFK = oi[["blue"]], LGA = oi[["green"]])
    p <- plot_ly()
    for (st in intersect(names(wcol), a$station)) p <- add_lines(p, data = a[a$station == st, ], x = ~x, y = ~wind_mph, name = st, line = list(color = wcol[[st]], width = 1.5),
      hoverinfo = "text", text = ~paste0(station, " ", fdt(hour_time(i)), "<br>wind ", num(wind_mph, 0), " mph, gust ", num(gust_mph, 0), ", from ", dir_deg, " deg"))
    p |>
      layout(xaxis = date_ax(), yaxis = list(title = "Wind (mph)"), shapes = list(vline(pfmt(hour_time(isolate(hour_raw())))))) |>
      pcfg()
  })

  observe(session$sendCustomMessage("hour-line", list(ids = c("storm_rain", "storm_tide", "storm_wind"), shapes = list(vline(pfmt(hour_time(hour())))))))
}
