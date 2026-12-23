drivers_ui <- function() {
  nav_panel(
    "Rain vs tide", value = "drivers",
    layout_sidebar(
      fillable = FALSE,
      sidebar = sidebar(
        width = 280,
        radioButtons("drv_dur", "Rain duration for the ARI axis", setNames(ari_durs, c("1 hour", "3 hours", "6 hours", "24 hours")), inline = TRUE),
        radioButtons("drv_surge", "Surge measure", storm_surge),
        radioButtons("drv_plot", "Plot type", c("Scatter (each flood)" = "scatter", "Heat map (floods per area)" = "bins"), "bins"),
        checkboxGroupInput("drv_type", "Sensor type", c("Stormwater", "Tidal"), c("Stormwater", "Tidal"), inline = TRUE),
        p(class = "small text-muted",
          "ARI is the average recurrence interval of the heaviest rain at the sensor's rainfall grid cell during the flood: Atlas 14 at 1 year and above, ",
          "the empirical radar record below. Reference lines mark a 1 year storm and 1 ft of surge. Floods with no rain sit at the left edge. In the scatter, point size shows flood depth. Click a point to open the site."),
        p(class = "small text-muted", strong("Surge "), "is measured at the nearest NOAA tide gauge (the Battery, Kings Point or Sandy Hook), with the slow sea level offset removed. ",
          "At inland stormwater sites, high surge marks a coastal storm happening at the same time, not seawater reaching the street.")
      ),
      layout_columns(
        col_widths = c(8, 4),
        card(full_screen = TRUE, card_header(class = "d-block", textOutput("drv_title", inline = TRUE), div(class = "small text-muted fw-normal", textOutput("drv_sub", inline = TRUE))),
             plotlyOutput("drv_plot_out", height = "560px")),
        card(full_screen = TRUE, card_header(class = "d-block", textOutput("drv_bars_title", inline = TRUE), div(class = "small text-muted fw-normal", textOutput("drv_bars_sub", inline = TRUE))),
             plotlyOutput("drv_bars", height = "560px"))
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
  drv_q <- reactive(drv() |> summarize(rain = mean(x >= 1), surge = mean(y >= 1), .by = type) |> arrange(type))
  output$drv_title <- renderText({
    q <- drv_q(); req(nrow(q) > 0)
    lead <- "Rain recurrence intervals for floods: "
    if (nrow(q) == 1) return(paste0(lead, pct(q$rain), " of ", tolower(q$type), " floods followed rare rainfall"))
    hi <- q$type[which.max(q$rain)]; lo <- setdiff(q$type, hi)
    if (diff(range(q$rain)) < 0.005) return(paste0(lead, "stormwater and tidal floods follow rare rainfall about equally often"))
    paste0(lead, tolower(hi), " floods follow rare rainfall more often than ", tolower(lo), " floods")
  })
  output$drv_sub <- renderText({
    q <- drv_q(); req(nrow(q) > 0)
    paste0(vapply(seq_len(nrow(q)), \(k) paste0(q$type[k], " floods: ", pct(q$rain[k]), " followed a 1 year+ ", input$drv_dur, " h rain, ", pct(q$surge[k]), " had 1 ft+ surge at the gauge"), ""), collapse = ". ")
  })
  output$drv_plot_out <- renderPlotly({
    d <- drv(); req(nrow(d) > 0)
    xl <- paste0("Rain ARI, ", input$drv_dur, " h (years, log scale)")
    yl <- if (input$drv_surge == "surge_ft") "Surge at the gauge when the water peaked (ft)" else "Largest surge at the gauge in the flood window (ft)"
    if (input$drv_plot == "scatter") {
      p <- plot_ly(arrange(d, desc(tidal)), x = ~x, y = ~y, color = ~type, colors = type_col, type = "scatter", mode = "markers",
                   customdata = ~site_id, source = "drv",
                   marker = list(size = ~pmin(5 + depth_in / 2, 18), opacity = 0.6, line = list(color = "white", width = 0.5)),
                   hoverinfo = "text", text = ~paste0(site, "<br>", fdt(start), "<br>Depth ", num(depth_in, 1), " in",
                                                     "<br>Rain ", num(rain_sel, 2), " in, ARI ", num(x, 2), " yr",
                                                     "<br>Surge at gauge ", num(y, 2), " ft"))
    } else {
      p <- plot_ly(d, x = ~log10(x), y = ~y, type = "histogram2dcontour", colorscale = list(c(0, "#FFFFFF"), c(0.3, oi[["sky"]]), c(1, oi[["blue"]])),
                   ncontours = 12, contours = list(coloring = "heatmap"), showscale = FALSE, source = "drv", hovertemplate = "%{z} floods in this area<extra></extra>") |>
        add_markers(data = d[d$type == "Stormwater", ], x = ~log10(x), y = ~y, name = "Stormwater", marker = list(size = 3, opacity = 0.5, color = type_col[["Stormwater"]]), hoverinfo = "skip", inherit = FALSE) |>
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
    if (all(q$neither > 0.5)) "Most floods had neither heavy rain nor high surge" else "Floods with neither heavy rain nor high surge"
  })
  output$drv_bars_sub <- renderText({
    d <- drv(); req(nrow(d) > 0)
    q <- d |> summarize(neither = mean(quad == "Neither"), .by = type) |> arrange(desc(neither))
    paste0("Neither: ", paste0(pct(q$neither), " of ", tolower(q$type), " floods", collapse = ", "))
  })
  output$drv_bars <- renderPlotly({
    d <- drv(); req(nrow(d) > 0)
    lv <- c("Neither", "High surge at gauge only", "Heavy rain only", "Both")
    q <- d |> count(type, quad) |> mutate(share = n / sum(n), .by = type) |> mutate(quad = factor(quad, lv))
    plot_ly(q, y = ~quad, x = ~share, color = ~type, colors = type_col, type = "bar", orientation = "h",
            hoverinfo = "text", text = ~paste0(type, ": ", n, " floods (", pct(share), ")"), textposition = "none") |>
      layout(barmode = "group", xaxis = list(title = "Share of floods", tickformat = ".0%"), yaxis = list(title = "")) |>
      pcfg()
  })
}
