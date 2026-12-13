drivers_ui <- function() {
  nav_panel(
    "Rain vs tide", value = "drivers",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 280,
        radioButtons("drv_dur", "Rain duration for the ARI axis", setNames(ari_durs, c("1 hour", "3 hours", "6 hours", "24 hours")), inline = TRUE),
        radioButtons("drv_surge", "Surge measure", storm_surge),
        radioButtons("drv_plot", "Plot type", c("Scatter (each event)" = "scatter", "Density (binned counts)" = "bins"), "bins"),
        checkboxGroupInput("drv_type", "Sensor type", c("Rain", "Tidal"), c("Rain", "Tidal"), inline = TRUE),
        p(class = "small text-muted",
          "ARI is the average recurrence interval of the heaviest rain at the sensor's rainfall grid cell during the flood: Atlas 14 at 1 year and above, ",
          "the empirical radar record below. Reference lines mark a 1 year storm and 1 ft of surge. Events with no rain sit at the left edge. Click a point to open the site."),
        p(class = "small text-muted", strong("Surge "), "is measured at the nearest NOAA tide gauge (the Battery, Kings Point or Sandy Hook), with the slow sea level offset removed. ",
          "At inland rain sites, high surge marks a coastal storm happening at the same time, not seawater reaching the street.")
      ),
      layout_columns(
        col_widths = c(8, 4),
        card(full_screen = TRUE, card_header(textOutput("drv_title", inline = TRUE)), plotlyOutput("drv_plot_out", height = "560px")),
        card(full_screen = TRUE, card_header(textOutput("drv_bars_title", inline = TRUE)), plotlyOutput("drv_bars", height = "560px"))
      )
    )
  )
}

drivers_server <- function(input, output, session, goto_site) {
  drv <- reactive({
    a <- events[[paste0("ari_", input$drv_dur, "h")]]
    events |>
      mutate(x = pmax(coalesce(a, 0.01), 0.01), y = .data[[input$drv_surge]], rain_sel = .data[[paste0("rain_", input$drv_dur, "h")]],
             quad = case_when(x >= 1 & y >= 1 ~ "Both", x >= 1 ~ "Heavy rain only", y >= 1 ~ "High surge at gauge only", TRUE ~ "Neither")) |>
      filter(!is.na(y), type %in% input$drv_type)
  })
  output$drv_title <- renderText({
    d <- drv(); req(nrow(d) > 0)
    q <- d |> summarize(rain = mean(x >= 1), surge = mean(y >= 1), .by = type)
    paste(vapply(seq_len(nrow(q)), \(k) paste0(q$type[k], " floods: ", pct(q$rain[k]), " followed a 1 year+ ", input$drv_dur, " h rain, ", pct(q$surge[k]), " had 1 ft+ surge at the gauge"), ""), collapse = ". ")
  })
  output$drv_plot_out <- renderPlotly({
    d <- drv(); req(nrow(d) > 0)
    xl <- paste0("Rain ARI, ", input$drv_dur, " h (years, log scale)")
    yl <- if (input$drv_surge == "surge_ft") "Surge at the gauge when the water peaked (ft)" else "Largest surge at the gauge in the event window (ft)"
    if (input$drv_plot == "scatter") {
      p <- plot_ly(arrange(d, desc(tidal)), x = ~x, y = ~y, color = ~type, colors = type_col, type = "scatter", mode = "markers",
                   customdata = ~site_id, source = "drv",
                   marker = list(size = ~pmin(5 + depth_in / 2, 18), opacity = 0.6, line = list(color = "white", width = 0.5)),
                   hoverinfo = "text", text = ~paste0(site, "<br>", fdt(start), "<br>Depth ", num(depth_in, 1), " in",
                                                     "<br>Rain ", num(rain_sel, 2), " in, ARI ", num(x, 2), " yr",
                                                     "<br>Surge at gauge ", num(y, 2), " ft"))
    } else {
      p <- plot_ly(d, x = ~log10(x), y = ~y, type = "histogram2dcontour", colorscale = list(c(0, "#FFFFFF"), c(0.3, oi[["sky"]]), c(1, oi[["blue"]])),
                   ncontours = 12, contours = list(coloring = "heatmap"), showscale = FALSE, source = "drv", hovertemplate = "%{z} events in this bin<extra></extra>") |>
        add_markers(data = d[d$type == "Rain", ], x = ~log10(x), y = ~y, name = "Rain", marker = list(size = 3, opacity = 0.5, color = type_col[["Rain"]]), hoverinfo = "skip", inherit = FALSE) |>
        add_markers(data = d[d$type == "Tidal", ], x = ~log10(x), y = ~y, name = "Tidal", marker = list(size = 3, opacity = 0.5, color = type_col[["Tidal"]]), hoverinfo = "skip", inherit = FALSE)
    }
    lx <- if (input$drv_plot == "scatter") 1 else 0
    p |>
      layout(xaxis = list(title = xl, type = if (input$drv_plot == "scatter") "log" else "linear",
                          tickvals = if (input$drv_plot == "bins") log10(c(0.01, 0.1, 1, 10, 100)), ticktext = if (input$drv_plot == "bins") c("0.01", "0.1", "1", "10", "100")),
             yaxis = list(title = yl, zeroline = FALSE),
             shapes = list(list(type = "line", xref = "x", yref = "paper", x0 = lx, x1 = lx, y0 = 0, y1 = 1, line = list(color = "#555555", dash = "dash", width = 1)),
                           list(type = "line", xref = "paper", yref = "y", x0 = 0, x1 = 1, y0 = 1, y1 = 1, line = list(color = "#555555", dash = "dash", width = 1)))) |>
      pcfg() |> event_register("plotly_click")
  })
  observeEvent(plotly_click(input, "drv"), {
    cd <- plotly_click(input, "drv")$customdata
    if (length(cd) && !is.na(cd[[1]])) goto_site(cd[[1]])
  })
  output$drv_bars_title <- renderText({
    d <- drv(); req(nrow(d) > 0)
    q <- d |> summarize(neither = mean(quad == "Neither"), .by = type) |> arrange(desc(neither))
    paste0(if (all(q$neither > 0.5)) "Most floods had neither heavy rain nor high surge at the gauge: " else "Floods with neither heavy rain nor high surge at the gauge: ",
           paste0(pct(q$neither), " at ", tolower(q$type), " sites", collapse = ", "))
  })
  output$drv_bars <- renderPlotly({
    d <- drv(); req(nrow(d) > 0)
    lv <- c("Neither", "High surge at gauge only", "Heavy rain only", "Both")
    q <- d |> count(type, quad) |> mutate(share = n / sum(n), .by = type) |> mutate(quad = factor(quad, lv))
    plot_ly(q, y = ~quad, x = ~share, color = ~type, colors = type_col, type = "bar", orientation = "h",
            hoverinfo = "text", text = ~paste0(type, ": ", n, " events (", pct(share), ")"), textposition = "none") |>
      layout(barmode = "group", xaxis = list(title = "Share of events", tickformat = ".0%"), yaxis = list(title = "")) |>
      pcfg()
  })
}

clusters_ui <- function() {
  nav_panel(
    "Flood types", value = "clusters",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 280,
        sliderInput("k", "Number of clusters (k)", min(clus_k), max(clus_k), 3, step = 1, ticks = FALSE),
        selectInput("cl_x", "X axis", clus_axes, "ari_yr"),
        selectInput("cl_y", "Y axis", clus_axes, "summer_share"),
        p(class = "small text-muted", paste0("k-means on six standardized site features (", paste(sub("^(.)", "\\L\\1", names(clus_feats), perl = TRUE), collapse = ", "),
          "; events, duration and storm ARI on a log scale) for the ", nrow(clus_sites), " sites with at least 3 events and half a sensor-year. Clusters are named from their medians (and whether most of their sites are tidal) and ordered by flood rate.")),
        p(class = "small text-muted", strong("Caveat: "), "these are segments, not natural types. The sites form a gradient from frequent, long, dry-weather floods to storm-driven ones, and no clustering method we tried separated them much better than shuffled data. Treat the groups as a convenient way to sort sites, and expect a few sites to switch groups as k changes.")
      ),
      layout_columns(
        col_widths = c(6, 6),
        card(full_screen = TRUE, card_header(textOutput("cl_title", inline = TRUE)), plotlyOutput("cl_scatter", height = "430px")),
        card(full_screen = TRUE, card_header("Where each flood type sits"), leafletOutput("cl_map", height = "430px"))
      ),
      card(card_header("Cluster medians"), DTOutput("cl_table"))
    )
  )
}

clusters_server <- function(input, output, session, goto_site) {
  cl <- reactive({
    f <- clus_fits[[as.character(input$k)]]
    d <- clus_sites |> mutate(raw = f$cluster)
    ord <- d |> summarize(r = median(events_per_year), .by = raw) |> arrange(desc(r))
    d <- d |> mutate(cl = match(raw, ord$raw))
    nm <- d |>
      summarize(rate = median(events_per_year), depth = median(depth_med), tidal = mean(tidal), dur = median(duration_med),
                summer = median(summer_share), .by = cl) |>
      arrange(cl) |>
      mutate(name = paste0(if_else(tidal > 0.5, "Tidal", "Rain"), ", ",
                           case_when(rate > 10 ~ "chronic", rate > 2 ~ "frequent", TRUE ~ "occasional"), ", ",
                           case_when(depth > 6 ~ "deep", depth > 2 ~ "moderate depth", TRUE ~ "shallow"),
                           if_else(dur > 90, ", slow to drain", ""), if_else(summer < 0.3, ", off-season", "")),
             name = make.unique(name, " "), name = paste0(cl, ". ", name))
    d |> mutate(cluster = factor(nm$name[cl], nm$name))
  })
  output$cl_title <- renderText({
    d <- cl()
    top <- d |> summarize(n = n(), r = median(events_per_year), .by = cluster) |> arrange(cluster)
    paste0(input$k, " flood types explain ", pct(clus_share[[as.character(input$k)]]), " of the spread; the most flood-prone (",
           sub("^\\d\\. ", "", top$cluster[1]), ") is ", top$n[1], " sites at ", num(top$r[1], 1), " events per sensor-year")
  })
  cl_axis <- \(v) list(title = names(clus_axes)[clus_axes == v], type = if (v %in% clus_log) "log" else "linear",
                       tickformat = if (v %in% c("dry_share", "summer_share")) ".0%" else "")
  cl_hover <- \(v, d) if (v %in% c("events_per_year", "depth_med")) "" else
    paste0("<br>", sub(", log scale", "", names(clus_axes)[clus_axes == v]), ": ", if (v %in% c("dry_share", "summer_share")) pct(d[[v]]) else num(d[[v]], if (v == "ari_yr") 2 else 0))
  output$cl_scatter <- renderPlotly({
    d <- cl()
    plot_ly(d, x = d[[input$cl_x]], y = d[[input$cl_y]], color = ~cluster, colors = cluster_col[seq_len(input$k)], type = "scatter", mode = "markers",
            customdata = ~site_id, source = "cl", marker = list(size = 10, opacity = 0.8, line = list(color = "white", width = 1)),
            hoverinfo = "text", text = paste0(d$site, "<br>", d$cluster, "<br>", num(d$events_per_year, 1), " events per sensor-year, median depth ", num(d$depth_med, 1), " in",
                                              cl_hover(input$cl_x, d), cl_hover(input$cl_y, d))) |>
      layout(xaxis = cl_axis(input$cl_x), yaxis = cl_axis(input$cl_y),
             legend = list(orientation = "v", x = 1.02, y = 1)) |>
      pcfg() |> event_register("plotly_click")
  })
  observeEvent(plotly_click(input, "cl"), {
    cd <- plotly_click(input, "cl")$customdata
    if (length(cd)) goto_site(cd[[1]])
  })
  output$cl_map <- renderLeaflet({
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |> basemap() |> setView(-73.92, 40.70, 10)
  })
  observe({
    req(input$cl_map_zoom)
    d <- cl()
    pal <- setNames(cluster_col[seq_len(input$k)], levels(d$cluster))
    leafletProxy("cl_map") |> clearGroup("cl") |> removeControl("cl_legend") |>
      addCircleMarkers(data = d, lng = ~lon, lat = ~lat, radius = 6, group = "cl", layerId = ~paste0("cl", site_id), color = "white", weight = 1,
                       fillColor = ~unname(pal[as.character(cluster)]), fillOpacity = 0.9, label = ~paste0(site, ": ", cluster)) |>
      addLegend("bottomright", colors = unname(pal), labels = names(pal), opacity = 0.9, layerId = "cl_legend")
  })
  observeEvent(input$cl_map_marker_click, goto_site(sub("^cl", "", input$cl_map_marker_click$id)))
  output$cl_table <- renderDT({
    d <- cl() |>
      summarize(Sites = n(), `Tidal sites` = sum(tidal), `Events per sensor-year` = median(events_per_year), `Median depth (in)` = median(depth_med),
                `Median duration (min)` = median(duration_med), `Dry-weather share` = median(dry_share), `Summer share` = median(summer_share),
                `Storm ARI (yr)` = median(storm_ari_med, na.rm = TRUE), .by = cluster) |>
      arrange(cluster) |> rename(Cluster = cluster)
    datatable(d, rownames = FALSE, selection = "none", class = "compact stripe", options = list(dom = "t", paging = FALSE, columnDefs = desc_first(d))) |>
      formatRound(c("Events per sensor-year", "Median depth (in)", "Storm ARI (yr)"), 1) |>
      formatRound("Median duration (min)", 0) |> formatPercentage(c("Dry-weather share", "Summer share"), 0)
  })
}
