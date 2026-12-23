hs_views <- list(
  Frequency = c(Floods = "events", `Sensor-years` = "sensor_years", `Floods per sensor-year` = "events_per_year",
                Installed = "installed", `Last flood` = "last_event"),
  Severity = c(`Median depth (in)` = "depth_med", `90th pct depth (in)` = "depth_p90", `Max depth (in)` = "depth_max",
               `Share over 4 in` = "over4_share", `Median duration (min)` = "duration_med", `Longest (min)` = "duration_max",
               `Median drain (min)` = "drain_med"),
  Rain = c(`Median peak 1 h rain (in)` = "rain1_med", `Median 24 h rain (in)` = "rain24_med", `Median storm ARI (yr)` = "storm_ari_med",
           `Share with ARI 1 yr+` = "ari1_share", `Median citywide 1 h rain (in)` = "city_rain_med"),
  Tide = c(`Tidal flood share` = "tidal_share", `Dry-weather share` = "dry_share", `Median water level (ft)` = "tide_med",
           `Median gauge surge at peak (ft)` = "surge_med", `Largest gauge surge (ft)` = "surge_top", `Nearest NOAA gauge` = "gauge_name"),
  `Flood maps` = c(Limited = "map_limited", Moderate = "map_moderate", `Moderate 2050` = "map_moderate_2050",
                   `Extreme 2080` = "map_extreme_2080", `Floods per sensor-year` = "events_per_year")
)
hs_round <- c(sensor_years = 1, events_per_year = 1, depth_med = 1, depth_p90 = 1, depth_max = 1, duration_med = 0, duration_max = 0,
              drain_med = 0, rain1_med = 2, rain24_med = 2, storm_ari_med = 2, city_rain_med = 2, tide_med = 2, surge_med = 2, surge_top = 2)
hs_pct <- c("over4_share", "ari1_share", "tidal_share", "dry_share")
hs_sort <- c(Frequency = "events_per_year", Severity = "depth_med", Rain = "storm_ari_med", Tide = "dry_share", `Flood maps` = "events_per_year")
hs_asc <- c("storm_ari_med")
hs_lead <- c(Frequency = "floods most often", Severity = "floods deepest", Rain = "floods with the least rain", Tide = "floods most in dry weather", `Flood maps` = "floods most often")

hotspots_ui <- function() {
  nav_panel(
    "Hotspots", value = "hotspots",
    layout_sidebar(
      fillable = TRUE, border = FALSE, border_radius = FALSE,
      sidebar = sidebar(
        width = 260,
        radioButtons("hs_view", "View", names(hs_views)),
        selectInput("hs_boro", "Borough", c("All", sort(unique(sites$borough)))),
        radioButtons("hs_type", "Site type", c("All", "Stormwater", "Tidal"), inline = TRUE),
        sliderInput("hs_min_years", "Minimum sensor-years", 0, 5, 3, step = 0.25),
        p(class = "small text-muted", "Rates are floods per sensor-year, so newer sensors compare fairly with older ones. The minimum record (3 sensor-years by default) hides sites with too little data. Lower it to include newer sensors. In the Severity, Rain and Tide views, sites with fewer than 3 floods sort last.")
      ),
      as_fill_carrier(div(class = "hs-wrap",
          div(class = "card hs-top", role = "button", tabindex = "0", title = "Open this site's profile",
              onclick = "Shiny.setInputValue('hs_top_click', Date.now(), {priority: 'event'})",
              onkeydown = "if (event.key === 'Enter' || event.key === ' ') { event.preventDefault(); this.click(); }",
              uiOutput("hs_top")),
          as_fill_carrier(div(class = "hs-dt",
              div(class = "hs-hint", icon("hand-pointer"), " Click any row to open that site's profile"),
              DTOutput("hs_table", height = "100%")))))
    )
  )
}

hotspots_server <- function(input, output, session, goto_site) {
  hs_data <- reactive({
    s <- sites |> filter(sensor_years >= input$hs_min_years)
    if (input$hs_boro != "All") s <- filter(s, borough == input$hs_boro)
    if (input$hs_type != "All") s <- filter(s, type == input$hs_type)
    k <- hs_sort[[input$hs_view]]
    few <- if (input$hs_view %in% c("Severity", "Rain", "Tide")) s$events < 3 else rep(FALSE, nrow(s))
    s[order(few, if (k %in% hs_asc) s[[k]] else -s[[k]], -s$events, na.last = TRUE), ]
  })
  output$hs_top <- renderUI({
    s <- hs_data()
    if (!nrow(s)) return(div(class = "hs-top-inner text-muted", "No sites match these filters. Lower the minimum sensor-years or widen the borough and site type."))
    v <- input$hs_view; k <- hs_sort[[v]]
    lab <- names(hs_views[[v]])[hs_views[[v]] == k]
    filt <- paste0(if (input$hs_boro == "All") "All boroughs" else input$hs_boro, ", ",
                   if (input$hs_type == "All") "all site types" else paste(tolower(input$hs_type), "sites"), ", ",
                   if (input$hs_min_years > 0) paste("at least", format(input$hs_min_years), if (input$hs_min_years == 1) "sensor-year" else "sensor-years") else "any record length",
                   if (v %in% c("Severity", "Rain", "Tide")) ". Sites with 3 or more floods rank first")
    col <- type_col[[s$type[1]]]
    div(class = "hs-top-inner", style = paste0("border-left-color: ", col),
        div(class = "hs-top-rank", "#1"),
        div(class = "hs-top-main",
            div(class = "hs-top-kicker", paste0(hs_lead[[v]], ", of ", nrow(s), " sites")),
            div(class = "hs-top-site", s$site[1],
                span(class = "badge rounded-pill ms-2", style = paste0("background: ", col, "; color: ", if (s$type[1] == "Stormwater") "#1A1A1A" else "#FFFFFF"), s$type[1])),
            div(class = "hs-top-ctx", filt)),
        div(class = "hs-top-metric",
            div(class = "hs-top-value", if (k %in% hs_pct) pct(s[[k]][1]) else num(s[[k]][1], if (k == "storm_ari_med") 2 else 1)),
            div(class = "hs-top-label", lab)),
        tags$button(type = "button", class = "btn btn-primary btn-sm hs-top-btn", tabindex = "-1", "Open profile ", icon("arrow-right")))
  })
  observeEvent(input$hs_top_click, {
    s <- hs_data()
    if (nrow(s)) goto_site(s$site_id[1])
  })
  output$hs_table <- renderDT({
    cols <- hs_views[[input$hs_view]]
    s <- hs_data()
    d <- data.frame(Rank = seq_len(nrow(s)), Site = s$site, Borough = s$borough, Type = s$type, check.names = FALSE)
    for (nm in names(cols)) d[[nm]] <- if (is.factor(s[[cols[[nm]]]])) as.character(s[[cols[[nm]]]]) else s[[cols[[nm]]]]
    dt <- datatable(d, rownames = FALSE, selection = "single", class = "compact stripe hover nowrap", fillContainer = TRUE,
                    options = list(paging = FALSE, deferRender = TRUE, scrollX = TRUE, dom = "fti", order = list(),
                                   columnDefs = c(desc_first(d, also = c("Installed", "Last flood")), list(dt_dates(d, c("Installed", "Last flood"))))))
    r <- intersect(names(cols)[cols %in% names(hs_round)], names(d))
    for (nm in r) dt <- formatRound(dt, nm, hs_round[[cols[[nm]]]])
    p <- names(cols)[cols %in% hs_pct]
    if (length(p)) dt <- formatPercentage(dt, p, 0)
    if (input$hs_view == "Flood maps")
      dt <- formatStyle(dt, names(cols)[1:4], backgroundColor = styleEqual(names(map_col), c("#F2F2F2", "#D6ECF8", "#9CC5E3")))
    dt
  })
  observeEvent(input$hs_table_rows_selected, {
    id <- hs_data()$site_id[input$hs_table_rows_selected]
    selectRows(dataTableProxy("hs_table"), NULL)
    goto_site(id)
  })
}
