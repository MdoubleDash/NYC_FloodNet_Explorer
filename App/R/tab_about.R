about_ui <- function() {
  src <- \(name, x) tags$li(txt(strong(name), ": ", x))
  nav_panel(
    "About", value = "about",
    div(class = "about-text",
        h3("How to use this app"),
        p(txt("FloodNet tags each site as tidal (tidally influenced, mostly on the shoreline) or not. This app calls the rest stormwater sites: they flood when rain runs off the street faster than the drains can carry it away.")),
        p(txt("Start on ", strong("Overview"), " for the main finding: tidal and stormwater flooding are two different problems. The ", strong("Hotspots"),
          " tab ranks every site. Switch the view to see the same sites by frequency, severity, the rain that floods them, tide and surge, or what DEP's flood maps predict. ",
          "Filter by borough, site type and minimum record length, then click any row to open the ", strong("Site profile"),
          ", which shows that street's flood history, depth distribution, what drives its depth, and every raw flood record with its depth curve. ",
          "Clicking a site on any map or a point in the Rain vs tide plot also opens its profile.")),
        p(txt(strong("Storms"), " replays a storm day hour by hour: press play to watch radar rain cross the city while sensors light up as they flood, ",
          "next to citywide rain, tide and surge at the gauges, and airport wind. ", strong("Rain vs tide"), " places every flood by how rare its rain was and how high the surge was at the nearest NOAA gauge. ",
          strong("Flood types"), " sorts every flood into one of three kinds (coastal-storm, summer rain, dry-weather) and shows each street by its mix of the three, with how sure we can be of its main kind. ",
          strong("Flood maps"), " overlays the sensors on DEP's modeled stormwater flood maps and reports how often the two agree.")),
        p("Use the app to see how a specific street floods and how it compares with the rest of the city, what happened on a block during a storm, ",
          "whether a flood came with heavy rain, a coastal surge or both, and whether the city's flood maps match what the sensors measured."),
        h3("Data sources"),
        tags$ul(
          src("FloodNet", "NYC Open Data, Street Flooding Events (aq7i-eu5q) and Sensor Deployment Metadata (kb2e-tjy3), pulled 12/8/2026. Each flood record has start, end, maximum depth, durations above 4, 12 and 24 in, and the full depth time series. Sensors within 55 m are merged into one site."),
          src("Radar rainfall", "NOAA MRMS MultiSensor QPE, 1 hour Pass 2, on a 0.01 degree grid over NYC and Newark, hourly from October 2020. Hourly rain comes from the public MRMS archives. Citywide rain is the mean of the grid cells with centers in NYC."),
          src("Rainfall frequency", "NOAA Atlas 14 Volume 10 depth-duration-frequency estimates at each sensor's grid cell, for 1, 2, 3, 6, 12 and 24 hours. Atlas 14 gives ARIs of 1 year and longer. For more common rain the app uses an empirical average recurrence interval from the radar record itself (independent storms separated by 12 dry hours, pooled over all sensor grid cells). The two agree at the 1 year depth."),
          src("Tides", "NOAA CO-OPS 6 minute water levels and predictions at The Battery, Kings Point and Sandy Hook, and USGS water levels at Jamaica Bay at Inwood, Rockaway Inlet and Great Kills Harbor, all in ft NAVD88. Each sensor uses its nearest gauge."),
          src("Wind", "Iowa Environmental Mesonet ASOS hourly reports at JFK, LaGuardia and Newark."),
          src("Flood maps", "NYC DEP Stormwater Flood Maps (NYC Open Data 9i7c-xyvv), shown as the NYC Emergency Management ArcGIS tile services. Sensors were classified by overlaying the polygons (the Limited layer by sampling tile pixels).")
        ),
        h3("Methods"),
        tags$ul(
          tags$li("Rates are floods per sensor-year. A sensor's time counts from installation until removal or the data pull, so recently installed sensors compare fairly with old ones."),
          tags$li("Rain for a flood is the largest running total at the sensor's rainfall grid cell ending between 2 hours before the start and the end of the flood. ARI is computed for each duration, and the flood's ARI is the largest."),
          tags$li(txt("Surge is observed minus predicted water level at the nearest NOAA gauge (the Battery, Kings Point or Sandy Hook), minus a centered 30-day running median of that difference. ",
                  "This takes out the sea level rise since NOAA's reference period (1983 to 2001), so what is left is the storm. ",
                  "High surge means 1 ft or more. ", "Surge at the hour the water peaked",
                  " (the default) is the surge in the hour of the highest water level during the flood. ", "Largest surge", " is the maximum over the flood window, which can come hours before or after high water.")),
          tags$li(txt("Flood kinds are k-means clusters (k = 3, 50 random starts) of individual floods on depth, duration, rain and its ARI, whether it was dry, surge at the gauge, and month. ",
                  "For the ", nrow(ft_sites), " sites with at least 3 floods and half a sensor-year, each street's mix is its own counts plus a nudge toward the typical mix of similar streets. ",
                  "The typical mix and the size of the nudge come from a Dirichlet-multinomial model fitted separately to tidal and other streets, because tidal streets get far more dry-weather floods. ",
                  "The same model gives each share a 90% range. \"How sure\" is the share of 1,000 random plausible mixes for the street that give the same main kind. ",
                  "We also tried sorting streets into types by their mix. Our tests could not show those types were real, so the app shows each street's own mix instead."))
        ),
        h3("Caveats"),
        tags$ul(
          tags$li("Sensor time varies widely: the network grew from a handful of sensors in 2021 to over 450 in 2026, so citywide counts rise with deployment. Ida flooded ", ida_day$sensors, " of only ", active_on(ida), " sensors then deployed."),
          tags$li("Surge is regional: three NOAA gauges stand in for the whole shoreline. At inland stormwater sites, high surge means a coastal storm was under way at the same time, not that seawater reached the street."),
          tags$li("The surge measure matters for tidal sites: a flood at high tide can have modest surge at the peak but a larger surge earlier in the window."),
          tags$li("A sensor reports flooding at one point. A dry sensor does not mean the block stayed dry. DEP's maps model fixed design storms, which differ from the historical storms the sensors recorded.")
        ),
        p(class = "small text-muted", "Built in R with shiny, bslib, plotly, leaflet and DT.")
    )
  )
}
