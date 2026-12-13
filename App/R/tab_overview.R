overview_ui <- function() {
  tidal_sites <- mean(sites$tidal); tidal_events <- mean(events$tidal)
  top_day <- slice_max(storm_days, sensors, n = 1)
  nav_panel(
    "Overview", value = "overview",
    layout_columns(
      col_widths = c(7, 5), fill = FALSE, class = "ov-top",
      div(class = "lead-text",
        h3("NYC floods in two different ways, and the sensors show both"),
        p(HTML(paste0(
          "FloodNet's ", num(nrow(sensors)), " street sensors recorded ", num(nrow(events)), " floods between ",
          format(min(events$date), "%B %Y"), " and ", format(max(events$date), "%B %Y"), ". <b>Tidal flooding</b> is chronic: ",
          pct(tidal_sites), " of sites, mostly on the Jamaica Bay, Rockaway and Bronx shorelines, produce ", pct(tidal_events),
          " of all events, every month of the year, often with no rain and little storm surge. <b>Rain flooding</b> is rare on any one street but hits the whole city at once: on ",
          fd(top_day$date), ", ", top_day$sensors, " sensors flooded in a single day."))),
        p(paste0("Rainfall comes from the citywide radar grid, not from the sensors, so it covers every street in every year: Ida (", fd(ida),
                 ") was the wettest day in the record, with ", num(ida_rain$rain, 1), " inches citywide and ", num(ida_rain$peak, 1),
                 " inches in one hour. FloodNet had only ", active_on(ida), " sensors then, and ", storm_days$sensors[storm_days$date == ida],
                 " of them flooded; today ", active_on(meta$pulled), " are deployed, so early storms look smaller in the flood counts than they were. ",
                 "Use the tabs to rank streets, replay storms hour by hour, ",
                 "and test what drives each flood: rain intensity, tide and surge, or both."))),
      layout_column_wrap(
        width = 1/3, fill = FALSE, class = "ov-kpis",
        kpi("Sensors", num(nrow(sensors)), paste(num(sum(is.na(sensors$removed))), "still deployed")),
        kpi("Sites", num(nrow(sites)), "sensors within 55 m"),
        kpi("Sensor-years", num(sum(sites$sensor_years)), "rate = floods / sensor-year"),
        kpi("Flood events", num(nrow(events)), paste0(pct(tidal_events), " at tidal sites"), theme = value_box_theme(bg = type_col[["Rain"]], fg = "#1A1A1A")),
        kpi("Worst storm: Ida", paste(num(ida_rain$rain, 1), "in"), paste0(fd(ida), ", ", num(ida_rain$peak, 1), " in/hr"), theme = "primary")
      )
    ),
    card(full_screen = TRUE, class = "ov-card ov-timeline",
         card_header("Rain floods come in citywide bursts while tidal floods never stop: the busiest flood days are recent storms, and Ida was the wettest day on record"),
         plotlyOutput("ov_timeline", height = "100%"),
         card_footer(class = "small text-muted", "Top: flood events per day by sensor type. Bottom: citywide rain (mean of rainfall grid cells over NYC, local day). The sensor network grew from ",
                     active_on(as.Date("2021-06-01")), " to ", active_on(meta$pulled), " sensors, so recent days can flood many more streets.")),
    layout_columns(
      col_widths = c(7, 5), class = "ov-bottom",
      card(full_screen = TRUE, class = "ov-card",
           card_header("The most flood-prone streets sit on the tidal shoreline; rain-flooding streets are spread across all five boroughs"),
           leafletOutput("ov_map", height = "100%"),
           card_footer(class = "small text-muted", "Circle size: events per sensor-year. Click a site to open its profile.")),
      card(full_screen = TRUE, class = "ov-card",
           card_header("Tidal flooding runs all year; rain flooding peaks in summer storms"),
           plotlyOutput("ov_season", height = "100%"))
    )
  )
}

overview_server <- function(input, output, session, goto_site) {
  output$ov_timeline <- renderPlotly({
    sd <- storm_days |> mutate(x = as.character(date))
    cd <- city_daily |> mutate(x = as.character(date))
    hov <- \(d) paste0(fd(d$date), "<br>", d$sensors, " sensors flooded<br>", d$tidal_events, " tidal, ", d$rain_events, " rain events")
    top <- slice_max(storm_days, sensors, n = 1, with_ties = FALSE)
    up <- plot_ly(sd, x = ~x, hoverinfo = "text", text = hov(sd)) |>
      add_bars(y = ~tidal_events, name = "Tidal events", marker = list(color = type_col[["Tidal"]]), textposition = "none") |>
      add_bars(y = ~rain_events, name = "Rain events", marker = list(color = type_col[["Rain"]]), textposition = "none") |>
      layout(barmode = "stack", yaxis = list(title = list(text = "Events", font = list(size = 11))))
    bot <- plot_ly(cd, x = ~x, y = ~rain, type = "bar", name = "Citywide rain", marker = list(color = oi[["sky"]]), textposition = "none",
                   hoverinfo = "text", text = ~paste0(fd(date), "<br>", num(rain, 2), " in citywide<br>peak hour ", num(peak, 2), " in")) |>
      layout(yaxis = list(title = list(text = "Rain (in)", font = list(size = 11))))
    subplot(up, bot, nrows = 2, shareX = TRUE, heights = c(0.6, 0.4), titleY = TRUE, margin = 0.03) |>
      layout(bargap = 0, xaxis = date_ax(),
             annotations = list(
               list(x = as.character(ida), y = ida_rain$rain, xref = "x", yref = "y2", text = "Ida", showarrow = TRUE, ax = 30, ay = -10,
                    font = list(color = oi[["vermillion"]], size = 13)),
               list(x = as.character(top$date), y = top$events, xref = "x", yref = "y",
                    text = paste(top$sensors, "sensors"), showarrow = TRUE, ax = -40, ay = 5, font = list(size = 12)))) |>
      pcfg()
  })

  output$ov_map <- renderLeaflet({
    s <- sites |> mutate(r = 3 + 2.2 * sqrt(events_per_year))
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      basemap() |>
      setView(-73.92, 40.70, 10) |>
      addCircleMarkers(data = arrange(s, events_per_year), lng = ~lon, lat = ~lat, radius = ~r, layerId = ~as.character(site_id),
                       stroke = TRUE, weight = 1, color = "white", fillColor = ~unname(type_col[type]), fillOpacity = 0.8,
                       label = ~paste0(site, ": ", num(events_per_year, 1), " events per sensor-year")) |>
      addLegend("bottomright", colors = unname(type_col), labels = names(type_col), title = "Site type", opacity = 0.9)
  })
  observeEvent(input$ov_map_marker_click, goto_site(input$ov_map_marker_click$id))

  output$ov_season <- renderPlotly({
    m <- events |> count(month, type) |> mutate(mon = factor(month.abb[month], month.abb))
    plot_ly(m, x = ~mon, y = ~n, color = ~type, colors = type_col, type = "bar", textposition = "none",
            hoverinfo = "text", text = ~paste0(mon, ": ", n, " ", tolower(type), " events")) |>
      layout(barmode = "group", xaxis = list(title = ""), yaxis = list(title = "Events, all years")) |>
      pcfg()
  })
}
