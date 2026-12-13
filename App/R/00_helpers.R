progress <- \(x) message("[progress] ", x)  # console note locally, loading-screen text in shinylive
progress("Loading R packages")
suppressPackageStartupMessages({
  library(shiny); library(bslib); library(dplyr); library(plotly); library(leaflet); library(DT)
})

oi <- c(orange = "#E69F00", sky = "#56B4E9", green = "#009E73", yellow = "#F0E442",
        blue = "#0072B2", vermillion = "#D55E00", purple = "#CC79A7", black = "#000000", gray = "#999999")
type_col <- c(Tidal = oi[["blue"]], Rain = oi[["orange"]])
map_col <- c(none = "#C8C8C8", nuisance = oi[["sky"]], deep = oi[["blue"]])
rate_col <- c("None" = "#C8C8C8", "Up to 1" = "#FA9FB5", "1 to 5" = "#DD3497", "Over 5" = "#7A0177")
dep_tile_col <- c(nuisance = "#73B2FF", deep = "#0070FF", high_tide = "#FFAA00")
cluster_col <- unname(oi[c("blue", "orange", "green", "vermillion", "purple", "sky", "yellow", "black")])
rain_bins <- c(0.01, 0.05, 0.1, 0.25, 0.5, 1, 2, 4)
rain_pal <- leaflet::colorBin(colorRampPalette(c("#DCEEFB", "#56B4E9", "#0072B2", "#062A4D"))(7),
                              domain = NULL, bins = rain_bins, na.color = "transparent")
scenarios <- c("Limited (2020s)" = "map_limited", "Moderate (2020s)" = "map_moderate",
               "Moderate (2050s sea level)" = "map_moderate_2050", "Extreme (2080s sea level)" = "map_extreme_2080")
scenario_tiles <- c(map_limited = "DEP_Stormwater_Flood_Limited_SLR_2020s", map_moderate = "DEP_Stormwater_Flood_Moderate_SLR_2020s",
                    map_moderate_2050 = "DEP_Stormwater_Flood_Moderate_SLR_2050s", map_extreme_2080 = "DEP_Stormwater_Flood_Extreme_SLR_2080s")
tile_url <- \(name) paste0("https://tiles.arcgis.com/tiles/8cuieNI8NbqQZQVJ/arcgis/rest/services/", name, "/MapServer/tile/{z}/{y}/{x}")

pct <- \(x, d = 0) paste0(format(round(100 * x, d), nsmall = d), "%")
num <- \(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")
pfmt <- \(t) format(t, "%Y-%m-%d %H:%M:%S")

basemap <- \(m) addProviderTiles(m, providers$Esri.WorldGrayCanvas, options = providerTileOptions(maxNativeZoom = 16, maxZoom = 19))

font_stack <- "Inter, system-ui, -apple-system, Segoe UI, Roboto, Arial, sans-serif"

pcfg <- function(p, legend = TRUE, ...) {
  leg <- if (is.list(legend)) legend else list(orientation = "h", x = 0, y = 1.12)
  b <- p |>
    plotly::layout(showlegend = !isFALSE(legend), legend = leg,
                   margin = list(l = 50, r = 15, t = 10, b = 40), font = list(family = font_stack, size = 13, color = "#1A1A1A"),
                   hoverlabel = list(align = "left", font = list(family = font_stack, size = 13)), ...) |>
    plotly::config(displaylogo = FALSE, modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d", "toggleSpikelines")) |>
    plotly::plotly_build()
  for (a in grep("^[xy]axis[0-9]*$", names(b$x$layout), value = TRUE)) {  # axis titles 14px unless a plot sets its own size
    t <- b$x$layout[[a]]$title
    if (is.character(t)) t <- list(text = t)
    if (is.list(t) && length(t$text) && nzchar(t$text[1]) && is.null(t$font$size)) b$x$layout[[a]]$title <- modifyList(t, list(font = list(size = 14)))
  }
  b
}

vline <- \(x, color = oi[["vermillion"]]) list(type = "line", xref = "x", yref = "paper", x0 = x, x1 = x, y0 = 0, y1 = 1,
                                              line = list(color = color, width = 2, dash = "dot"))

plotly_click <- \(input, src) { v <- input[[paste0("plotly_click-", src)]]; if (is.null(v)) NULL else jsonlite::fromJSON(v) }  # event_data() warns until the plot is drawn

txt <- \(...) HTML(paste0(vapply(Filter(Negate(is.null), list(...)), \(x) if (inherits(x, c("shiny.tag", "html"))) as.character(x) else htmltools::htmlEscape(as.character(x)), ""), collapse = ""))

kpi <- \(title, value, sub = NULL, theme = NULL) bslib::value_box(title = title, value = value, if (!is.null(sub)) htmltools::p(sub), theme = theme)

desc_first <- \(d, also = NULL, skip = c("Rank", "ID")) {
  i <- which((vapply(d, \(x) is.numeric(x) || inherits(x, c("Date", "POSIXct")), TRUE) | names(d) %in% also) & !names(d) %in% skip)
  list(list(targets = unname(i - 1), orderSequence = c("desc", "asc")))
}

mdy <- \(x) as.character(ifelse(is.na(x), NA_character_, paste0(as.integer(format(x, "%m")), "/", as.integer(format(x, "%d")), "/", format(x, "%Y"))))
fd <- \(x) mdy(x)
fdt <- \(x) as.character(ifelse(is.na(x), NA_character_, paste(mdy(x), format(x, "%H:%M"))))
date_ax <- \(...) list(type = "date", title = "", ...,
  tickformatstops = list(list(dtickrange = list(NULL, 86400000), value = "%H:%M<br>%-m/%-d/%Y"),
                         list(dtickrange = list(86400000, "M1"), value = "%-m/%-d/%Y"),
                         list(dtickrange = list("M1", "M6"), value = "%b %Y"),
                         list(dtickrange = list("M6", NULL), value = "%Y")))
dt_dates <- \(d, cols) list(targets = unname(which(names(d) %in% cols) - 1), render = DT::JS(
  "function(d, t) { if (t !== 'display' || !d) return d; var m = String(d).match(/^(\\d{4})-(\\d{2})-(\\d{2})(?:[ T](\\d{2}:\\d{2}))?/);",
  "return m ? (+m[2]) + '/' + (+m[3]) + '/' + m[1] + (m[4] ? ' ' + m[4] : '') : d; }"))
