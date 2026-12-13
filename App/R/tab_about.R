about_ui <- function() {
  src <- \(name, x) tags$li(txt(strong(name), ": ", x))
  nav_panel(
    "About", value = "about",
    div(class = "about-text",
        h3("How to use this app"),
        p(txt("Start on ", strong("Overview"), " for the main finding: tidal and rain flooding are two different problems. The ", strong("Hotspots"),
          " tab ranks every site; switch the view to see the same sites by frequency, severity, the rain that floods them, tide and surge, or what DEP's flood maps predict. ",
          "Filter by borough, site type and minimum record length, then click any row to open the ", strong("Site profile"),
          ", which shows that street's event history, depth distribution, what drives its depth, and every raw flood record with its depth curve. ",
          "Clicking a site on any map or a point in the Rain vs tide and Flood types plots also opens its profile.")),
        p(txt(strong("Storms"), " is a time machine: pick a storm day, press play, and watch the radar rain cross the city hour by hour while sensors light up as they flood, ",
          "next to citywide rain, tide and surge at the gauges, and airport wind. ", strong("Rain vs tide"), " places every event by how rare its rain was and how high the surge was at the nearest NOAA gauge; ",
          "changing the rain duration or surge measure changes the comparison, not the data. ", strong("Flood types"), " clusters sites on their flood behavior, with the number of clusters as an input. ",
          strong("Flood maps"), " overlays the sensors on DEP's modeled stormwater flood maps and reports how often the two agree.")),
        p("Static charts and maps can only show citywide summaries and a few chosen examples. This app answers the questions they cannot: how a specific street floods and how that compares with the rest of the city; ",
          "what happened on a given block during a storm or a surge event; whether a flood came with extreme rain, a coastal storm surge, or both; ",
          "and whether the city's flood maps match what the sensors actually measured on a given street."),
        h3("Data sources"),
        tags$ul(
          src("FloodNet", "NYC Open Data, Street Flooding Events (aq7i-eu5q) and Sensor Deployment Metadata (kb2e-tjy3), pulled 12/8/2026. Each event has start, end, maximum depth, durations above 4, 12 and 24 in, and the full depth time series. Sensors within 55 m are merged into one site."),
          src("Radar rainfall", "NOAA MRMS MultiSensor QPE, 1 hour Pass 2, on a 0.01 degree grid over NYC and Newark, hourly from October 2020. Hours missing from the main source were filled from the public MRMS archives (Pass 2, then Pass 1, then radar only). Citywide rain is the mean of the grid cells with centers in NYC."),
          src("Rainfall frequency", "NOAA Atlas 14 Volume 10 depth-duration-frequency estimates at each sensor's grid cell, for 1, 2, 3, 6, 12 and 24 hours. Atlas 14 gives return periods of 1 year and longer; for more common rain the app uses an empirical average recurrence interval from the radar record itself (independent storms separated by 12 dry hours, pooled over all sensor grid cells). The two agree at the 1 year depth."),
          src("Tides", "NOAA CO-OPS 6 minute water levels and predictions at The Battery, Kings Point and Sandy Hook, and USGS water levels at Jamaica Bay at Inwood, Rockaway Inlet and Great Kills Harbor, all in ft NAVD88. Each sensor uses its nearest gauge."),
          src("Wind", "Iowa Environmental Mesonet ASOS hourly reports at JFK, LaGuardia, Newark and Central Park."),
          src("Flood maps", "NYC DEP Stormwater Flood Maps (NYC Open Data 9i7c-xyvv), shown as the NYC Emergency Management ArcGIS tile services. Sensors were classified by overlaying the polygons (the Limited layer by sampling tile pixels).")
        ),
        h3("Methods"),
        tags$ul(
          tags$li("Rates are events per sensor-year: exposure runs from installation to removal or to the data pull, so recently installed sensors are comparable with old ones."),
          tags$li("Rain for an event is the largest running total at the sensor's rainfall grid cell ending between 2 hours before the start and the end of the flood. ARI is computed for each duration; the event ARI is the largest."),
          tags$li(txt("Surge is observed minus predicted water level at the nearest NOAA gauge (the Battery, Kings Point or Sandy Hook), with the slow sea level offset removed: ",
                  "a centered 30-day running median of the difference is subtracted, so surge measures the storm, not the sea level rise since NOAA's 1983 to 2001 tidal epoch. ",
                  "High surge means 1 ft or more. ", "Surge at the hour the water peaked",
                  " (the default) is the surge in the hour of the highest water level during the event; ", "largest surge", " is the maximum over the event window, which can come hours before or after high water.")),
          tags$li("Flood types are k-means clusters (25 random starts) on standardized site features, for sites with at least 3 events.")
        ),
        h3("Caveats"),
        tags$ul(
          tags$li("Sensor exposure varies widely: the network grew from a handful of sensors in 2021 to over 450 in 2026, so citywide counts rise with deployment. Ida flooded ", ida_day$sensors, " of only ", active_on(ida), " sensors then deployed."),
          tags$li("Surge is regional: three NOAA gauges stand in for the whole shoreline. At inland rain sites, high surge means a coastal storm was under way at the same time, not that seawater reached the street."),
          tags$li("The surge measure matters for tidal sites: a flood at high tide can have modest surge at the peak but a larger surge earlier in the window."),
          tags$li("A sensor reports flooding at one point. Not flooding at a sensor does not mean the block stayed dry, and DEP's maps model design storms, not the storms observed here.")
        ),
        p(class = "small text-muted", "Built in R with shiny, bslib, plotly, leaflet and DT.")
    )
  )
}
