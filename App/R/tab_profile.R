prof_x <- c(`Peak 1 hour rain at the sensor (in)` = "rain_1h", `24 hour rain at the sensor (in)` = "rain_24h",
            `Water level at nearest gauge (ft NAVD88)` = "tide_ft", `Surge at NOAA gauge, at peak water (ft)` = "surge_ft")

profile_ui <- function() {
  nav_panel(
    "Site profile", value = "profile",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 320,
        selectizeInput("site", "Site", site_choices, selected = default_site),
        uiOutput("prof_facts"),
        leafletOutput("prof_map", height = "230px")
      ),
      uiOutput("prof_kpis"),
      layout_columns(
        col_widths = c(7, 5),
        card(full_screen = TRUE,
             card_header(class = "d-block", textOutput("prof_hist_title", inline = TRUE),
                         div(class = "small text-muted fw-normal", "Each point is one flood recorded by this sensor. Height is the maximum depth, and bigger points lasted longer.")),
             plotlyOutput("prof_history", height = "300px")),
        card(full_screen = TRUE, card_header(textOutput("prof_depth_title", inline = TRUE)), plotlyOutput("prof_depth", height = "300px"))
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(full_screen = TRUE,
             card_header(class = "d-flex justify-content-between align-items-center",
                         textOutput("prof_drv_title", inline = TRUE),
                         div(style = "width: 290px;", selectInput("prof_x", NULL, prof_x, width = "100%", selectize = FALSE))),
             plotlyOutput("prof_driver", height = "300px")),
        card(full_screen = TRUE, card_header(textOutput("prof_curve_title", inline = TRUE)), plotlyOutput("prof_curve", height = "300px"))
      ),
      card(full_screen = TRUE,
           card_header("Every flood recorded at this site. Select a row to see its depth over time."),
           DTOutput("prof_events"))
    )
  )
}

profile_server <- function(input, output, session) {
  site <- reactive({ req(input$site); sites[sites$site_id == as.integer(input$site), ] })
  ev <- reactive(events[events$site_id == as.integer(input$site), ] |> arrange(desc(start)))

  output$prof_facts <- renderUI({
    s <- site()
    maps <- sapply(scenarios, \(k) as.character(s[[k]]))
    tagList(
      p(txt(strong(s$borough), ", ", tolower(s$type), " site, ", s$n_sensors, if (s$n_sensors > 1) " sensors" else " sensor",
            ", installed ", fd(s$installed), if (!is.na(s$removed)) paste0(", removed ", fd(s$removed)), ".",
            br(), "Nearest tide gauge: ", tide_names[[s$gauge]], ". The ground at the sensor is ", num(s$ground_in, 1), " in above the lowest nearby point.")),
      tags$table(class = "table table-sm small mb-2",
                 tags$thead(tags$tr(tags$th("DEP flood map"), tags$th("Class"))),
                 tags$tbody(lapply(names(maps), \(n) tags$tr(tags$td(n), tags$td(style = "white-space:nowrap",
                   span(style = paste0("display:inline-block;width:10px;height:10px;margin-right:5px;background:", map_col[[maps[[n]]]])), maps[[n]]))))))
  })

  output$prof_kpis <- renderUI({
    s <- site(); e <- ev()
    rank <- sum(sites$events_per_year > s$events_per_year & sites$sensor_years >= 1) + 1
    layout_column_wrap(
      width = "160px", fill = FALSE,
      kpi("Floods", num(s$events), paste(num(s$sensor_years, 1), "sensor-years")),
      kpi("Per sensor-year", num(s$events_per_year, 1), if (s$sensor_years >= 1) paste0("rank ", rank, " of ", sum(sites$sensor_years >= 1)) else "under 1 sensor-year"),
      kpi("Median depth", if (nrow(e)) paste(num(s$depth_med, 1), "in") else "none", if (nrow(e)) paste("max", num(s$depth_max, 1), "in")),
      kpi("Median duration", if (nrow(e)) paste(num(s$duration_med, 0), "min") else "none", if (nrow(e)) paste0(pct(s$dry_share), " in dry weather")),
      kpi("Last flood", if (nrow(e)) fd(s$last_event) else "never", NULL)
    )
  })

  output$prof_map <- renderLeaflet({
    leaflet(options = leafletOptions(zoomControl = FALSE, preferCanvas = TRUE)) |>
      basemap() |>
      addCircleMarkers(data = sites, lng = ~lon, lat = ~lat, radius = 2, stroke = FALSE, fillColor = oi[["gray"]], fillOpacity = 0.6) |>
      setView(-73.92, 40.70, 10)
  })
  observe({
    req(input$prof_map_zoom)
    s <- site()
    leafletProxy("prof_map") |> clearGroup("sel") |>
      addCircleMarkers(lng = s$lon, lat = s$lat, radius = 8, group = "sel", color = "black", weight = 2,
                       fillColor = type_col[[s$type]], fillOpacity = 1, label = s$site) |>
      setView(s$lon, s$lat, 13)
  })

  output$prof_hist_title <- renderText({
    e <- ev(); s <- site()
    if (!nrow(e)) return(paste(s$site, "has not flooded since it was installed"))
    by_y <- site_year[site_year$site_id == s$site_id & site_year$sensor_years > 0.25, ] |> mutate(r = events / sensor_years)
    yb <- by_y[which.max(by_y$r), ]
    if (!nrow(yb)) return(paste(s$site, "has had", nrow(e), if (nrow(e) == 1) "flood" else "floods"))
    paste0(s$site, " has had ", nrow(e), if (nrow(e) == 1) " flood" else " floods", ", with ", yb$year, " the worst year (", num(yb$r, 1), " floods per sensor-year)")
  })
  output$prof_history <- renderPlotly({
    e <- ev(); req(nrow(e) > 0)
    plot_ly(e, x = ~pfmt(start), y = ~depth_in, type = "scatter", mode = "markers",
            marker = list(color = type_col[[site()$type]], size = ~pmin(6 + sqrt(duration_min) / 2, 22), opacity = 0.75, line = list(color = "white", width = 1)),
            hoverinfo = "text", text = ~paste0(fdt(start), "<br>Depth ", num(depth_in, 1), " in, ", num(duration_min), " min",
                                              "<br>Peak 1 h rain ", num(rain_1h, 2), " in<br>Gauge surge ", num(surge_ft, 2), " ft")) |>
      layout(xaxis = date_ax(), yaxis = list(title = "Max depth (in)", rangemode = "tozero")) |>
      pcfg(legend = FALSE)
  })

  output$prof_depth_title <- renderText({
    e <- ev(); s <- site(); req(nrow(e) > 0)
    ref <- events$depth_in[events$type == s$type]
    paste0("Median depth ", num(s$depth_med, 1), " in vs ", num(median(ref), 1), " in at all ", tolower(s$type), " sites")
  })
  output$prof_depth <- renderPlotly({
    e <- ev(); s <- site(); req(nrow(e) > 0)
    ref <- events$depth_in[events$type == s$type]
    br <- list(start = 0, end = max(36, max(e$depth_in)) + 1, size = 1)
    plot_ly(alpha = 0.7) |>
      add_histogram(x = ref, histnorm = "percent", xbins = br, name = paste("All", tolower(s$type), "sites"), marker = list(color = "#C8C8C8")) |>
      add_histogram(x = e$depth_in, histnorm = "percent", xbins = br, name = "This site", marker = list(color = type_col[[s$type]])) |>
      layout(barmode = "overlay", xaxis = list(title = "Max depth (in)", range = c(0, min(br$end, 40))), yaxis = list(title = "Share of floods (%)")) |>
      pcfg()
  })

  output$prof_drv_title <- renderText({
    e <- ev(); req(nrow(e) > 0)
    x <- e[[input$prof_x]]; ok <- !is.na(x)
    r <- if (sum(ok) >= 5) cor(x[ok], e$depth_in[ok], method = "spearman") else NA
    lab <- gsub(" at the sensor| \\(.*", "", names(prof_x)[prof_x == input$prof_x])
    if (is.na(r)) return(paste("Depth vs", tolower(lab)))
    paste0(lab, if (abs(r) >= 0.4) " tracks depth " else if (abs(r) >= 0.2) " loosely tracks depth " else " barely explains depth ", "(correlation = ", num(r, 2), ")")
  })
  output$prof_driver <- renderPlotly({
    e <- ev(); req(nrow(e) > 0)
    plot_ly(e, x = e[[input$prof_x]], y = ~depth_in, type = "scatter", mode = "markers", key = ~event_id,
            marker = list(color = type_col[[site()$type]], size = 9, opacity = 0.75, line = list(color = "white", width = 1)),
            hoverinfo = "text", text = ~paste0(fdt(start), "<br>Depth ", num(depth_in, 1), " in")) |>
      layout(xaxis = list(title = names(prof_x)[prof_x == input$prof_x]), yaxis = list(title = "Max depth (in)", rangemode = "tozero")) |>
      pcfg(legend = FALSE)
  })

  output$prof_events <- renderDT({
    e <- ev()
    d <- data.frame(ID = e$event_id, Sensor = e$sensor, Start = format(e$start, "%Y-%m-%d %H:%M"), `Duration (min)` = e$duration_min,
                    `Depth (in)` = e$depth_in, `To peak (min)` = e$to_peak_min, `Drain (min)` = e$drain_min, `Rain 1 h (in)` = e$rain_1h,
                    `Rain 24 h (in)` = e$rain_24h, `ARI (yr)` = e$ari, `Water level (ft)` = e$tide_ft, `Gauge surge at peak (ft)` = e$surge_ft,
                    `Largest gauge surge (ft)` = e$surge_max_ft, `Wind (mph)` = e$wind_mph, check.names = FALSE)
    datatable(d, rownames = FALSE, selection = list(mode = "single", selected = if (nrow(d)) which.max(d$`Depth (in)`)),
              class = "compact stripe hover", options = list(pageLength = 10, scrollX = TRUE, dom = "tip", columnDefs = c(desc_first(d, also = "Start"), list(dt_dates(d, "Start"))))) |>
      formatRound(c("Duration (min)", "To peak (min)", "Drain (min)", "Wind (mph)"), 0) |>
      formatRound(c("Depth (in)"), 1) |>
      formatRound(c("Rain 1 h (in)", "Rain 24 h (in)", "ARI (yr)", "Water level (ft)", "Gauge surge at peak (ft)", "Largest gauge surge (ft)"), 2)
  })
  sel_event <- reactive({
    e <- ev(); req(nrow(e) > 0)
    k <- input$prof_events_rows_selected
    if (length(k) && k <= nrow(e)) e[k, ] else e[which.max(e$depth_in), ]
  })
  output$prof_curve_title <- renderText({
    e <- sel_event()
    paste0("Flood on ", mdy(e$start), " at ", format(e$start, "%H:%M"), ": peaked at ", num(e$depth_in, 1), " in after ", num(e$to_peak_min, 0), " minutes and drained after ", num(e$duration_min, 0))
  })
  output$prof_curve <- renderPlotly({
    e <- sel_event(); s <- series[[e$event_id]]
    plot_ly(x = s$secs / 60, y = s$depth, type = "scatter", mode = "lines", line = list(color = type_col[[e$type]], width = 2), fill = "tozeroy",
            fillcolor = paste0(type_col[[e$type]], "33"), hoverinfo = "text", text = paste0(num(s$secs / 60, 0), " min: ", num(s$depth, 1), " in")) |>
      layout(xaxis = list(title = "Minutes since flood start"), yaxis = list(title = "Depth (in)", rangemode = "tozero")) |>
      pcfg(legend = FALSE)
  })
}
