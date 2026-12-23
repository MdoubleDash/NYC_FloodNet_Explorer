clusters_ui <- function() {
  nav_panel(
    "Flood types", value = "clusters",
    tags$style(HTML("
      .ft-key { font-size: 0.82rem; color: #4A5866; margin: 0.2rem 0 0; }
      .ft-wrap .card { margin-bottom: 0.6rem; } .ft-wrap .card-body { padding: 0.6rem 0.8rem; } .ft-wrap .bslib-grid { align-items: start; gap: 0.6rem; }
      table.ft-kinds { width: 100%; font-size: 0.82rem; } table.ft-kinds th, table.ft-kinds td { padding: 0.15rem 0.3rem; text-align: right; }
      table.ft-kinds th:first-child, table.ft-kinds td:first-child { text-align: left; white-space: nowrap; }
      .ft-dot { display: inline-block; width: 9px; height: 9px; border-radius: 50%; margin-right: 5px; }")),
    layout_sidebar(
      fillable = FALSE, class = "ft-wrap",
      sidebar = sidebar(
        width = 280,
        sliderInput("ft_nudge", "Nudge for streets with few floods", 0.5, 20, ft_nudge0, step = 0.5, ticks = FALSE),
        uiOutput("ft_nudge_note"),
        sliderInput("ft_min", "Minimum floods per street", 3, 10, 6, step = 1, ticks = FALSE),
        uiOutput("ft_min_note"),
        p(class = "small", "Each flood is sorted into one of three kinds: coastal-storm, summer rain, or dry-weather (no rain on the radar). ",
          "Each street is then placed by its mix of the three."),
        p(class = "small", "We looked for distinct types of street and found a smooth spread instead, so each street is shown by its own mix.")
      ),
      layout_columns(
        col_widths = c(8, 4),
        card(full_screen = TRUE, card_header("Each street's mix of flood kinds"),
             plotlyOutput("ft_tern", height = "470px"),
             div(class = "ft-key", "Fainter dots: we are less sure of the street's main kind of flood. Bigger dots: more floods. Grey rings: too few floods to tell.")),
        div(
          card(card_header("Street"),
               selectizeInput("ft_street", NULL, choices = NULL, width = "100%", options = list(placeholder = "Type a street name")),
               uiOutput("ft_card"),
               actionLink("ft_profile", "Open this street's profile", style = "font-size:0.88rem;")),
          card(card_header(textOutput("ft_tbl_title", inline = TRUE)), uiOutput("ft_tbl"))
        )
      ),
      layout_columns(
        col_widths = c(8, 4),
        card(full_screen = TRUE, card_header("Each street's main kind of flood"), leafletOutput("ft_map", height = "340px")),
        card(card_header("The three kinds of flood"),
             tags$table(class = "ft-kinds",
               tags$tr(tags$th(""), tags$th("Floods"), tags$th("Depth"), tags$th("Hours"), tags$th("Jun-Sep")),
               lapply(seq_len(nrow(kind_desc)), \(i) with(kind_desc[i, ], tags$tr(
                 tags$td(span(class = "ft-dot", style = paste0("background:", kind_col[[kind]])), kinds[[kind]]),
                 tags$td(num(n)), tags$td(paste0(num(depth, 1), " in")), tags$td(num(hours, 1)), tags$td(pct(summer)))))),
             p(class = "small", style = "margin:0.3rem 0 0; font-size:0.8rem;", paste0("Medians across all ", num(nrow(events)), " floods.")))
      )
    )
  )
}

clusters_server <- function(input, output, session, goto_site) {
  few_col <- "#9AA5B1"
  keep <- reactive(ft_n >= input$ft_min)
  fit <- reactive(ft_mix_at(input$ft_nudge))
  d <- reactive({
    f <- fit()
    ft_sites |> mutate(n = ft_n, c_storm = ft_cnt[, "storm"], c_rain = ft_cnt[, "rain"], c_dry = ft_cnt[, "dry"],
                       storm = f$mix[, "storm"], rain = f$mix[, "rain"], dry = f$mix[, "dry"],
                       main = names(kinds)[f$main], sure = f$sure, kept = keep(), sz = pmin(6 + 2 * log2(n / 3), 18))
  })

  output$ft_nudge_note <- renderUI(p(class = "small",
    "Each street is treated as if it also had ", strong(input$ft_nudge),
    paste0(" typical floods (", paste(pct(ft_typical), c("coastal-storm", "summer rain", "dry-weather"), collapse = ", "), "). "),
    paste0("Small streets move a lot, busy streets barely move. The data suggest about ", ft_nudge0, ".")))
  output$ft_min_note <- renderUI({
    k <- keep()
    p(class = "small", strong(sum(k)), paste0(" of ", length(k), " streets have at least "), input$ft_min, paste0(" floods (", pct(sum(ft_n[k]) / sum(ft_n)), " of all floods). "),
      "The other ", sum(!k), " are shown as grey rings: too few floods to tell.")
  })

  hover <- \(x) paste0("<b>", x$site, "</b><br>", x$n, " floods: ", x$c_storm, " coastal-storm, ", x$c_rain, " summer rain, ", x$c_dry, " dry-weather",
                       ifelse(x$kept, paste0("<br>Likely mix: ", pct(x$storm), " / ", pct(x$rain), " / ", pct(x$dry),
                                             "<br>Main kind: ", kinds[x$main], " (", pct(x$sure), " sure)"),
                              "<br>Too few floods to tell"))
  ax <- \(t) list(title = list(text = t, font = list(size = 13)), tickformat = ".0%", tickfont = list(size = 11), linecolor = "#888888", gridcolor = "#E5E5E5")
  fade <- \(s) 0.25 + 0.7 * pmax(0, (s - 0.4) / 0.6)
  add_pts <- \(p, x, name, col, op, ring = FALSE) add_trace(p, type = "scatterternary", mode = "markers", name = name,
    a = x$dry, b = x$storm, c = x$rain, customdata = x$site_id, hoverinfo = "text", text = hover(x),
    marker = if (ring) list(color = "rgba(0,0,0,0)", size = x$sz, line = list(color = few_col, width = 1.4))
             else list(color = col, size = x$sz, opacity = op, line = list(color = "white", width = 0.6)))

  sel <- reactiveVal(ft_sites$site_id[which.max(ft_sites$events)])

  output$ft_tern <- renderPlotly({
    x <- d(); p <- plot_ly(source = "ft")
    p <- add_pts(p, x[!x$kept, ], "Too few floods to tell", NULL, NULL, ring = TRUE)
    for (m in names(kinds)) { xm <- x[x$kept & x$main == m, ]; if (nrow(xm)) p <- add_pts(p, xm, paste("Mainly", tolower(kinds[[m]])), kind_col[[m]], fade(xm$sure)) }
    xs <- x[x$site_id == sel(), ]
    p <- add_trace(p, type = "scatterternary", mode = "markers", a = xs$dry, b = xs$storm, c = xs$rain, showlegend = FALSE, hoverinfo = "skip",
                   marker = list(color = "rgba(0,0,0,0)", size = xs$sz + 12, line = list(color = "#1A1A1A", width = 2.5)))
    p |> layout(ternary = list(sum = 1, aaxis = ax("Dry-weather"), baxis = ax("Coastal-storm"), caxis = ax("Summer rain"), bgcolor = "#FFFFFF"),
                font = list(family = font_stack, size = 13, color = "#1A1A1A"), hoverlabel = list(align = "left", font = list(family = font_stack, size = 13)),
                legend = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.12, yanchor = "top", font = list(size = 12)),
                margin = list(l = 60, r = 60, t = 40, b = 70)) |>
      config(displaylogo = FALSE, modeBarButtonsToRemove = c("select2d", "lasso2d")) |> event_register("plotly_click")
  })

  observeEvent(plotly_click(input, "ft"), { cd <- plotly_click(input, "ft")$customdata; if (length(cd)) sel(as.integer(cd[[1]])) })
  observeEvent(input$ft_map_marker_click, sel(as.integer(input$ft_map_marker_click$id)))
  updateSelectizeInput(session, "ft_street", choices = ft_choices, selected = isolate(sel()), server = TRUE)
  observeEvent(input$ft_street, if (nzchar(input$ft_street) && as.integer(input$ft_street) != sel()) sel(as.integer(input$ft_street)), ignoreInit = TRUE)
  observeEvent(sel(), if (!identical(as.character(sel()), input$ft_street)) updateSelectizeInput(session, "ft_street", choices = ft_choices, selected = sel(), server = TRUE), ignoreInit = TRUE)
  observeEvent(input$ft_profile, goto_site(sel()))

  output$ft_card <- renderUI({
    x <- d() |> filter(site_id == sel()); req(nrow(x) == 1)
    bar <- \(cnt_k, k) div(style = "display:flex;align-items:center;gap:0.5rem;font-size:0.9rem;",
                           span(style = "width:7.5rem;", kinds[[k]]),
                           div(style = paste0("height:12px;border-radius:3px;background:", kind_col[[k]], ";width:", round(150 * cnt_k / x$n), "px;")),
                           span(cnt_k))
    div(
      p(class = "small", style = "margin-bottom:0.5rem;", paste0(x$borough, if (x$tidal) " | tidal site", " | ", x$n, " floods over ", num(x$sensor_years, 1), " sensor-years")),
      bar(x$c_storm, "storm"), bar(x$c_rain, "rain"), bar(x$c_dry, "dry"),
      if (x$kept) p(style = "margin:0.6rem 0 0;", "Main kind: ", strong(style = paste0("color:", kind_col[[x$main]]), kinds[[x$main]]), paste0(" (", pct(x$sure), " sure)"))
      else p(class = "small", style = "margin:0.6rem 0 0;", paste0("Only ", x$n, " floods, fewer than the minimum of ", input$ft_min, ": too few to tell what kind of flooding this street gets."))
    )
  })

  output$ft_map <- renderLeaflet({
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |> basemap() |> setView(-73.93, 40.70, zoom = 10) |>
      addLegend("topright", colors = c(unname(kind_col), few_col), labels = c(paste("Mainly", tolower(kinds)), "Too few floods to tell"), opacity = 0.9)
  })
  observe({
    req(input$ft_map_zoom)
    x <- d()
    fill <- unname(kind_col[x$main]); fill[!x$kept] <- few_col
    leafletProxy("ft_map") |> clearGroup("ft") |>
      addCircleMarkers(data = x, lng = ~lon, lat = ~lat, group = "ft", layerId = ~site_id, radius = ~sz / 2.2, color = "white", weight = 0.8,
                       fillColor = fill, fillOpacity = ifelse(x$kept, fade(x$sure), 0.5), label = ~paste0(site, ": ", n, " floods"))
  })
  observe(priority = -10, {
    req(input$ft_map_zoom)
    x <- d(); xs <- x[x$site_id == sel(), ]
    leafletProxy("ft_map") |> clearGroup("ft_sel") |>
      addCircleMarkers(data = xs, lng = ~lon, lat = ~lat, group = "ft_sel", radius = ~sz / 2.2 + 6, color = "#1A1A1A", weight = 2.5, fill = FALSE)
  })

  output$ft_tbl_title <- renderText(paste0("Streets by main kind (at least ", input$ft_min, " floods)"))
  output$ft_tbl <- renderUI({
    t <- d() |> filter(kept) |>
      summarize(streets = n(), storm = sum(c_storm) / sum(n), rain = sum(c_rain) / sum(n), dry = sum(c_dry) / sum(n), sure = median(sure), .by = main) |>
      arrange(match(main, names(kinds)))
    tagList(
      lapply(seq_len(nrow(t)), \(i) div(style = "margin-bottom:0.55rem;",
        div(style = "font-size:0.86rem;",
            span(class = "ft-dot", style = paste0("background:", kind_col[[t$main[i]]])), kinds[[t$main[i]]],
            span(class = "text-muted", style = "font-size:0.8rem;", paste0("  ", t$streets[i], " streets, ", pct(t$sure[i]), " sure"))),
        div(style = "display:flex;width:100%;height:9px;border-radius:2px;overflow:hidden;margin-top:3px;",
            title = paste0(pct(t$storm[i]), " coastal-storm, ", pct(t$rain[i]), " summer rain, ", pct(t$dry[i]), " dry-weather"),
            lapply(names(kinds), \(k) div(style = paste0("background:", kind_col[[k]], ";width:", 100 * t[[k]][i], "%;")))))),
      p(class = "small", style = "margin:0.2rem 0 0; font-size:0.8rem;", "Bars: actual shares of coastal-storm, summer rain and dry-weather floods (hover for numbers). Sure: median across streets."))
  })
}
