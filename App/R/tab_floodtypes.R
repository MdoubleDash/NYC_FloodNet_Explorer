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
        sliderInput("ft_min", "Minimum floods per street", 3, 10, 6, step = 1, ticks = FALSE),
        sliderInput("ft_sure", "How sure we must be of a street's main kind", 50, 95, 80, step = 5, post = "%", ticks = FALSE),
        uiOutput("ft_sure_note"),
        p(class = "small", "Each flood is sorted into one of three kinds: coastal-storm, summer rain, or dry-weather (no rain on the radar). ",
          "Each street is then placed by its mix of the three."),
        p(class = "small", "Streets with few floods are nudged toward the typical mix of similar streets. Tidal streets get a lot more dry-weather floods, so they are nudged toward a different mix than other streets.")
      ),
      layout_columns(
        col_widths = c(8, 4),
        card(full_screen = TRUE, card_header("Each street's mix of flood kinds"),
             plotlyOutput("ft_tern", height = "470px"),
             div(class = "ft-key", "Crosses: the typical mix for tidal and other streets. Fainter points: less sure of the main kind.")),
        div(
          card(card_header("Street"),
               selectizeInput("ft_street", NULL, choices = NULL, width = "100%", options = list(placeholder = "Type a street name")),
               uiOutput("ft_card"),
               actionLink("ft_profile", "Open this street's profile", style = "font-size:0.88rem;")),
          card(card_header("Tidal and other streets"), uiOutput("ft_groups"))
        )
      ),
      layout_columns(
        col_widths = c(8, 4),
        card(full_screen = TRUE, card_header("Each street's main kind of flood"), leafletOutput("ft_map", height = "340px")),
        card(card_header(textOutput("ft_tbl_title", inline = TRUE)), uiOutput("ft_tbl"))
      )
    )
  )
}

clusters_server <- function(input, output, session, goto_site) {
  few_col <- "#9AA5B1"
  mix_txt <- \(m) paste(pct(m), c("coastal-storm", "summer rain", "dry-weather"), collapse = ", ")
  d <- reactive(ft_sites |> mutate(n = ft_n, c_storm = ft_cnt[, "storm"], c_rain = ft_cnt[, "rain"], c_dry = ft_cnt[, "dry"],
                                   storm = ft_mix[, "storm"], rain = ft_mix[, "rain"], dry = ft_mix[, "dry"],
                                   main = names(kinds)[ft_main], sure = ft_sure, few = ft_n < input$ft_min, unsure = ft_sure < input$ft_sure / 100,
                                   kept = !few & !unsure, sz = pmin(6 + 2 * log2(n / 3), 18)))

  output$ft_sure_note <- renderUI({
    x <- d()
    tagList(
      p(class = "small", strong(sum(x$kept)), paste0(" of ", nrow(x), " streets pass both bars. The other ", sum(!x$kept), " are grey rings: "),
        paste0(sum(x$few & !x$unsure), " have too few floods, ", sum(x$unsure & !x$few), " are not sure enough, and ", sum(x$few & x$unsure), " fail both.")),
      p(class = "small", "The two bars overlap. The flood count is a simple rule anyone can check. How sure also looks at how lopsided a street's floods are and what similar streets get, ",
        "so a street with 4 floods that are all summer rain can be sure, while one with 15 floods split evenly may not be."))
  })

  rng <- \(x, k) paste0(pct(x[[k]]), " (", pct(ft_lo[match(x$site_id, ft_sites$site_id), k]), " to ", pct(ft_hi[match(x$site_id, ft_sites$site_id), k]), ")")
  hover <- \(x) paste0("<b>", x$site, "</b>", ifelse(x$tidal, " (tidal)", ""), "<br>", x$n, " floods: ", x$c_storm, " coastal-storm, ", x$c_rain, " summer rain, ", x$c_dry, " dry-weather",
                       "<br>Likely share of coastal-storm ", rng(x, "storm"), "<br>summer rain ", rng(x, "rain"), "<br>dry-weather ", rng(x, "dry"),
                       ifelse(x$kept, paste0("<br>Main kind: ", kinds[x$main], " (", pct(x$sure), " sure)"),
                              paste0("<br>Not named: ", ifelse(x$few, "too few floods", ""), ifelse(x$few & x$unsure, " and ", ""), ifelse(x$unsure, paste0("only ", pct(x$sure), " sure"), ""))))
  ax <- \(t) list(title = list(text = t, font = list(size = 13)), tickformat = ".0%", tickfont = list(size = 11), linecolor = "#888888", gridcolor = "#E5E5E5")
  fade <- \(s) 0.25 + 0.7 * pmax(0, (s - 0.4) / 0.6)
  sym <- \(x) ifelse(x$tidal, "diamond", "circle")
  add_pts <- \(p, x, grp, col, op, ring = FALSE) add_trace(p, type = "scatterternary", mode = "markers", legendgroup = grp, showlegend = FALSE,
    a = x$dry, b = x$storm, c = x$rain, customdata = x$site_id, hoverinfo = "text", text = hover(x),
    marker = if (ring) list(color = few_col, size = x$sz, symbol = paste0(sym(x), "-open"), line = list(color = few_col, width = 1.4))
             else list(color = col, size = x$sz, opacity = op, symbol = sym(x), line = list(color = "white", width = 0.6)))

  sel <- reactiveVal(ft_sites$site_id[which.max(ft_sites$events)])

  output$ft_tern <- renderPlotly({
    x <- d(); p <- plot_ly(source = "ft")
    p <- add_pts(p, x[!x$kept, ], "grey", NULL, NULL, ring = TRUE)
    for (m in names(kinds)) { xm <- x[x$kept & x$main == m, ]; if (nrow(xm)) p <- add_pts(p, xm, m, kind_col[[m]], fade(xm$sure)) }
    # legend-only entries: squares for color (legend 1), circle vs diamond for street type (legend 2)
    key <- \(p, name, col, symbol, grp, leg) add_trace(p, type = "scatterternary", mode = "markers", a = NA, b = NA, c = NA, name = name, legendgroup = grp, legend = leg,
                                                    hoverinfo = "skip", marker = list(color = col, symbol = symbol, size = 11))
    for (m in names(kinds)) p <- key(p, paste("Mainly", tolower(kinds[[m]])), kind_col[[m]], "square", m, "legend")
    p <- key(p, "Too few floods or not sure enough", few_col, "square-open", "grey", "legend")
    p <- key(p, "Tidal streets", "#4A5866", "diamond", "shape_t", "legend2")
    p <- key(p, "Other streets", "#4A5866", "circle", "shape_o", "legend2")
    p <- add_trace(p, type = "scatterternary", mode = "markers+text", a = c(ft_typ_tid[["dry"]], ft_typ_oth[["dry"]]), b = c(ft_typ_tid[["storm"]], ft_typ_oth[["storm"]]),
                   c = c(ft_typ_tid[["rain"]], ft_typ_oth[["rain"]]), text = c("Typical tidal", "Typical other"), textposition = c("top center", "top left"), textfont = list(size = 11),
                   showlegend = FALSE, hoverinfo = "skip", marker = list(symbol = "x-thin", size = 12, line = list(color = "#1A1A1A", width = 2)))
    xs <- x[x$site_id == sel(), ]
    p <- add_trace(p, type = "scatterternary", mode = "markers", a = xs$dry, b = xs$storm, c = xs$rain, showlegend = FALSE, hoverinfo = "skip",
                   marker = list(color = "rgba(0,0,0,0)", size = xs$sz + 12, line = list(color = "#1A1A1A", width = 2.5)))
    p |> layout(ternary = list(sum = 1, aaxis = ax("Dry-weather"), baxis = ax("Coastal-storm"), caxis = ax("Summer rain"), bgcolor = "#FFFFFF"),
                font = list(family = font_stack, size = 13, color = "#1A1A1A"), hoverlabel = list(align = "left", font = list(family = font_stack, size = 13)),
                legend = list(orientation = "h", x = 0.5, xanchor = "center", yref = "container", y = 0, yanchor = "bottom", font = list(size = 12), itemsizing = "constant"),
                legend2 = list(orientation = "v", xref = "container", x = 1, xanchor = "right", yref = "container", y = 1, yanchor = "top", font = list(size = 12), itemsizing = "constant", itemclick = FALSE, itemdoubleclick = FALSE),
                margin = list(l = 60, r = 60, t = 40, b = 95)) |>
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
    i <- match(x$site_id, ft_sites$site_id)
    # range bar: light band from low to high, dark tick at the likely share, on a 0 to 100% scale
    row <- \(cnt_k, k) div(style = "display:flex;align-items:center;gap:0.5rem;font-size:0.88rem;margin-bottom:0.15rem;",
      span(style = "width:6.8rem;", kinds[[k]]), span(style = "width:1.8rem;text-align:right;", cnt_k),
      div(style = "position:relative;width:120px;height:12px;background:#EEF1F4;border-radius:3px;",
          div(style = paste0("position:absolute;top:0;height:12px;border-radius:3px;opacity:0.35;background:", kind_col[[k]], ";left:", 100 * ft_lo[i, k], "%;width:", 100 * (ft_hi[i, k] - ft_lo[i, k]), "%;")),
          div(style = paste0("position:absolute;top:-2px;height:16px;width:3px;background:", kind_col[[k]], ";left:calc(", 100 * x[[k]], "% - 1px);"))),
      span(style = "font-size:0.8rem;color:#4A5866;", paste0(pct(ft_lo[i, k]), "-", pct(ft_hi[i, k]))))
    div(
      p(class = "small", style = "margin-bottom:0.5rem;", paste0(x$borough, if (x$tidal) " | tidal site", " | ", x$n, " floods over ", num(x$sensor_years, 1), " sensor-years")),
      div(class = "small text-muted", style = "font-size:0.78rem;margin-bottom:0.2rem;", "Floods, then the likely share with a 90% range"),
      row(x$c_storm, "storm"), row(x$c_rain, "rain"), row(x$c_dry, "dry"),
      if (x$kept) p(style = "margin:0.6rem 0 0;", "Main kind: ", strong(style = paste0("color:", kind_col[[x$main]]), kinds[[x$main]]), paste0(" (", pct(x$sure), " sure)"))
      else p(class = "small", style = "margin:0.6rem 0 0;", paste0("Most likely ", tolower(kinds[[x$main]]), " (", pct(x$sure), " sure), but not named: ",
        paste(c(if (x$few) paste0("only ", x$n, " floods, fewer than ", input$ft_min), if (x$unsure) paste0("below the bar of ", input$ft_sure, "% sure")), collapse = ", and "), "."))
    )
  })

  output$ft_groups <- renderUI({
    g <- \(lab, typ, n) div(style = "margin-bottom:0.55rem;",
      div(style = "font-size:0.86rem;", lab, span(class = "text-muted", style = "font-size:0.8rem;", paste0("  ", n, " streets"))),
      div(style = "display:flex;width:100%;height:9px;border-radius:2px;overflow:hidden;margin-top:3px;", title = mix_txt(typ),
          lapply(names(kinds), \(k) div(style = paste0("background:", kind_col[[k]], ";width:", 100 * typ[[k]], "%;")))),
      div(class = "text-muted", style = "font-size:0.78rem;", mix_txt(typ)))
    tagList(g("Tidal streets", ft_typ_tid, sum(ft_tidal)), g("Other streets", ft_typ_oth, sum(!ft_tidal)),
            p(class = "small", style = "margin:0; font-size:0.8rem;", "Typical mix for a street in each group. This is the one grouping the data clearly support, and it is known before looking at the floods."))
  })

  output$ft_map <- renderLeaflet({
    leaflet(options = leafletOptions(preferCanvas = TRUE)) |> basemap() |> setView(-73.93, 40.70, zoom = 10) |>
      addLegend("topright", colors = c(unname(kind_col), few_col), labels = c(paste("Mainly", tolower(kinds)), "Too few floods or not sure enough"), opacity = 0.9)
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

  output$ft_tbl_title <- renderText(paste0("Streets by main kind (", input$ft_min, "+ floods, ", input$ft_sure, "%+ sure)"))
  output$ft_tbl <- renderUI({
    t <- d() |> filter(kept) |> summarize(streets = n(), tidal = sum(tidal), floods = median(n), .by = main) |> arrange(match(main, names(kinds)))
    tagList(
      tags$table(class = "ft-kinds",
        tags$tr(tags$th(""), tags$th("Streets"), tags$th("Tidal"), tags$th("Median floods")),
        lapply(seq_len(nrow(t)), \(i) tags$tr(tags$td(span(class = "ft-dot", style = paste0("background:", kind_col[[t$main[i]]])), kinds[[t$main[i]]]),
                                              tags$td(t$streets[i]), tags$td(t$tidal[i]), tags$td(num(t$floods[i]))))),
      p(class = "small", style = "margin:0.4rem 0 0; font-size:0.8rem;", "The kinds of flood: coastal-storm floods are deep and long, summer rain floods shallow and short, dry-weather floods come with no rain and mostly at tidal streets."))
  })
}
